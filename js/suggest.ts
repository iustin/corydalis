/* Copyright (C) 2013 Iustin Pop

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU Affero General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.

*/

// Suggestions in the search boxes. While a search is typed, a box asks
// the server for suggestions for the text up to the caret
// (`getSearchCompleteR`), and shows the server's list under the box.
// The list has fields, the fixed words of a field, and values of the
// library.
//
// A box gets suggestions when it has the address of the lists in a
// `data-suggest-url` attribute. Without scripts, it is a plain text
// box.

// With the extension, as the unit tests run this file directly in Node.
import { type RequestEnv, getPagePart } from './http.ts';
import {
  RememberedAnswers,
  listPlace,
  textToComplete,
} from './suggest-logic.ts';

/**
 * How long (in ms) the typing must pause before the server is asked,
 * so that a word typed quickly is one request and not one per letter.
 */
export const TYPING_PAUSE_MS = 120;

/** How many answers of the server a box remembers. */
export const MOST_REMEMBERED = 50;

/** How far (in px) a list stays from the edges of the window. */
export const EDGE_MARGIN_PX = 8;

/** Dependencies of the suggestions, replaceable in the tests. */
export type SuggestEnv = {
  /** For the requests to the server. */
  request?: RequestEnv;
  /**
   * Runs a function after a time (in ms), and returns a function that
   * cancels that; defaults to a timer.
   */
  schedule?: (fn: () => void, ms: number) => () => void;
};

/**
 * The selector of a row of a list. `data-writes` has the text that the
 * row writes into the box.
 */
const ROW = 'li[role=option][data-writes]';

function timer(fn: () => void, ms: number): () => void {
  const id = setTimeout(fn, ms);
  return () => clearTimeout(id);
}

/** The list of an answer of the server and its rows. */
type Answer = { list: HTMLElement; rows: HTMLElement[] };

/** Reads an answer of the server; null if it has no rows. */
function readAnswer(doc: Document, html: string): Answer | null {
  const holder = doc.createElement('template');
  holder.innerHTML = html;
  const list = holder.content.querySelector<HTMLElement>('ul[role=listbox]');
  if (list === null) {
    return null;
  }
  const rows = [...list.querySelectorAll<HTMLElement>(ROW)];
  return rows.length === 0 ? null : { list, rows };
}

/**
 * Makes a search box show suggestions for the search typed into it.
 *
 * @param input the box, which has the address of the lists in
 *   `data-suggest-url`
 * @param name the start of the ids of the list and its rows, unique in
 *   the page
 */
export function suggestInBox(
  input: HTMLInputElement,
  name: string,
  env: SuggestEnv = {},
): void {
  const url = input.getAttribute('data-suggest-url');
  // An empty address would be the page's own address.
  if (!url) {
    throw new TypeError('The search box has no address for its suggestions');
  }
  const doc = input.ownerDocument;
  const schedule = env.schedule ?? timer;
  const answers = new RememberedAnswers(MOST_REMEMBERED);

  // The list is put into `anchor`, an element of no height that the
  // list hangs from. `anchor` goes right after the box, or after the
  // box's `.input-group` (the box and its button) when it is in one.
  const anchor = doc.createElement('div');
  anchor.className = 'search-suggestions-anchor';
  (input.closest('.input-group') ?? input).after(anchor);
  input.setAttribute('role', 'combobox');
  input.setAttribute('aria-autocomplete', 'list');
  input.setAttribute('aria-expanded', 'false');
  // The browser's own list of earlier entries would cover this one.
  input.setAttribute('autocomplete', 'off');

  /** The text that the shown list was asked for; null without a list. */
  let shownFor: string | null = null;
  /** Cancels the request that waits for a pause in the typing. */
  let cancelPause: (() => void) | null = null;
  /** Stops the request that the server has not answered yet. */
  let underWay: AbortController | null = null;

  /** The text to ask suggestions for now, if any (`textToComplete`). */
  const typed = () =>
    textToComplete(
      input.value,
      input.selectionStart ?? input.value.length,
      input.selectionEnd ?? input.value.length,
    );

  function hide(): void {
    anchor.replaceChildren();
    shownFor = null;
    input.setAttribute('aria-expanded', 'false');
    input.removeAttribute('aria-controls');
  }

  /** Drops the request that waits for a pause, and the one under way. */
  function stopAsking(): void {
    cancelPause?.();
    cancelPause = null;
    underWay?.abort();
    underWay = null;
  }

  function close(): void {
    stopAsking();
    hide();
  }

  /**
   * Puts the shown list where it has room, and tells the style sheet
   * how much (see `listPlace`).
   */
  function place(list: HTMLElement): void {
    const hung = anchor.getBoundingClientRect();
    const boxTop = input.getBoundingClientRect().top;
    const where = listPlace(
      {
        boxTop,
        boxBottom: hung.top,
        boxLeft: hung.left,
        listHeight: list.offsetHeight,
        windowWidth: doc.documentElement.clientWidth,
        windowHeight: doc.documentElement.clientHeight,
      },
      EDGE_MARGIN_PX,
    );
    list.classList.toggle('opens-up', where.opensUp);
    list.style.setProperty('--room-width', `${where.width}px`);
    list.style.setProperty('--room-height', `${where.height}px`);
    list.style.setProperty('--box-height', `${hung.top - boxTop}px`);
  }

  /** Shows the answer to a text, or no list if the answer has no rows. */
  function show(text: string, html: string): void {
    const answer = readAnswer(doc, html);
    if (answer === null) {
      hide();
      return;
    }
    // The answer has no ids: a page can have two boxes.
    answer.list.id = `${name}-list`;
    answer.rows.forEach((row, n) => {
      row.id = `${name}-row-${n}`;
    });
    anchor.replaceChildren(answer.list);
    shownFor = text;
    input.setAttribute('aria-expanded', 'true');
    input.setAttribute('aria-controls', answer.list.id);
    place(answer.list);
  }

  /** Asks the server for the suggestions for a text, and shows them. */
  async function request(text: string): Promise<void> {
    const stop = new AbortController();
    underWay = stop;
    let html: string;
    try {
      const address = new URL(url!, doc.baseURI);
      address.searchParams.set('q', text);
      html = await getPagePart(address.href, {
        ...env.request,
        signal: stop.signal,
      });
    } catch (err) {
      // A stopped request needs no report: `stopAsking` stopped it on
      // purpose.
      if (!stop.signal.aborted) {
        underWay = null;
        // The box works without suggestions, so this only logs. A list
        // for an older text must not stay, though.
        console.warn('Could not get the suggestions for the search:', err);
        hide();
      }
      return;
    }
    if (stop.signal.aborted) {
      return;
    }
    underWay = null;
    answers.set(text, html);
    // Not when the caret has moved since the text was asked for: the
    // answer is then for another text.
    if (typed() === text) {
      show(text, html);
    }
  }

  /**
   * Shows the suggestions for the text as it is now: at once if the
   * list is remembered, else when the typing pauses.
   */
  function ask(): void {
    const text = typed();
    stopAsking();
    if (text === null) {
      hide();
      return;
    }
    const remembered = answers.get(text);
    if (remembered !== undefined) {
      show(text, remembered);
      return;
    }
    const send = () => {
      cancelPause = null;
      request(text).catch((err: unknown) => {
        console.error('Showing the suggestions for the search failed:', err);
      });
    };
    cancelPause = schedule(send, TYPING_PAUSE_MS);
  }

  input.addEventListener('input', () => {
    // A shown list stays until the one for the new text replaces it.
    ask();
  });

  input.addEventListener('keydown', (event) => {
    // While a text is composed (by an input method) or with a
    // modifier, a key means something else.
    if (
      event.isComposing ||
      event.altKey ||
      event.ctrlKey ||
      event.metaKey ||
      event.shiftKey
    ) {
      return;
    }
    if (event.key === 'Escape') {
      if (shownFor !== null) {
        event.preventDefault();
      }
      close();
    }
  });

  input.addEventListener('blur', close);
}

/**
 * Makes the page's search boxes show suggestions.
 *
 * @returns how many boxes were set up
 */
export function setupSearchSuggestions(
  env: SuggestEnv = {},
  doc: Document = document,
): number {
  const boxes = doc.querySelectorAll<HTMLInputElement>(
    'input[data-suggest-url]',
  );
  boxes.forEach((box, n) => {
    suggestInBox(box, `search-suggestions-${n + 1}`, env);
  });
  return boxes.length;
}
