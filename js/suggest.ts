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
// library. A picked row writes its term into the box, which keeps the
// focus. Enter runs the search, as in a box without suggestions.
//
// A box gets suggestions when it has the address of the lists in a
// `data-suggest-url` attribute. Without scripts, it is a plain text
// box.
//
// Each row has, in `data-writes`, the text that replaces the text up
// to the caret when the row is picked. That text is only right for the
// text that the list was asked for. So the arrow keys, Enter and the
// mouse act on a list only while the text up to the caret is still the
// same (`isCurrent`). After another letter, the old list stays visible
// until the new one arrives, but does nothing.

// With the extension, as the unit tests run this file directly in Node.
import { type RequestEnv, getJSON } from './http.ts';
import {
  RememberedAnswers,
  listPlace,
  steppedRow,
  textAfterPick,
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

/** The reply of the server (`getSearchCompleteR`). */
type Suggestions = {
  /** The HTML of the list. */
  html: string;
};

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

/** A request that the server has not answered yet. */
type UnderWay = {
  /** The text that suggestions were asked for. */
  text: string;
  /** Stops the request. */
  stop: AbortController;
};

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

  /** The rows of the shown list. */
  let rows: HTMLElement[] = [];
  /** The text that the shown list was asked for; null without a list. */
  let shownFor: string | null = null;
  /** The active row of the shown list, if any. */
  let active: number | null = null;
  /** Cancels the request that waits for a pause in the typing. */
  let cancelPause: (() => void) | null = null;
  /** The request that the server has not answered yet. */
  let underWay: UnderWay | null = null;

  /** The text to ask suggestions for now, if any (`textToComplete`). */
  const typed = () =>
    textToComplete(
      input.value,
      input.selectionStart ?? input.value.length,
      input.selectionEnd ?? input.value.length,
    );

  /** Whether the shown list is for the text as it is now. */
  const isCurrent = () => shownFor !== null && shownFor === typed();

  function setActive(row: number | null, scroll: boolean): void {
    active = row;
    rows.forEach((element, n) => {
      element.setAttribute('aria-selected', String(n === row));
    });
    if (row === null) {
      input.removeAttribute('aria-activedescendant');
    } else {
      input.setAttribute('aria-activedescendant', rows[row].id);
      if (scroll) {
        rows[row].scrollIntoView({ block: 'nearest' });
      }
    }
  }

  function hide(): void {
    anchor.replaceChildren();
    rows = [];
    shownFor = null;
    active = null;
    input.setAttribute('aria-expanded', 'false');
    input.removeAttribute('aria-controls');
    input.removeAttribute('aria-activedescendant');
  }

  /** Drops the request that waits for a pause, and the one under way. */
  function stopAsking(): void {
    cancelPause?.();
    cancelPause = null;
    underWay?.stop.abort();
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
    rows = answer.rows;
    shownFor = text;
    input.setAttribute('aria-expanded', 'true');
    input.setAttribute('aria-controls', answer.list.id);
    setActive(null, false);
    place(answer.list);
  }

  /** Asks the server for the suggestions for a text, and shows them. */
  async function request(text: string): Promise<void> {
    const stop = new AbortController();
    underWay = { text, stop };
    let html: string;
    try {
      const address = new URL(url!, doc.baseURI);
      address.searchParams.set('q', text);
      ({ html } = await getJSON<Suggestions>(address.href, {
        ...env.request,
        signal: stop.signal,
      }));
      if (typeof html !== 'string') {
        throw new TypeError('Not a list of suggestions');
      }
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
    if (typed() === text) {
      show(text, html);
    } else {
      // The caret has moved since the text was asked for, so the answer
      // is for another text. A shown list may be for another text too:
      // `followCaret` checks.
      followCaret();
    }
  }

  /**
   * Shows the suggestions for the text as it is now: at once if the
   * list is remembered or `now` is set, else when the typing pauses.
   */
  function ask(now: boolean): void {
    const text = typed();
    if (shownFor !== null && text !== shownFor) {
      // The shown list is for another text. It stays until the list
      // for this text replaces it, but none of its rows is shown as
      // active (`isCurrent` keeps Enter and a click from picking one).
      setActive(null, false);
    }
    if (text !== null && text === underWay?.text) {
      // The answer is on its way already (a key that is held down
      // asks again and again).
      return;
    }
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
      if (typed() !== text) {
        // The caret has moved during the pause, so this text is no
        // longer the one to complete.
        followCaret();
        return;
      }
      request(text).catch((err: unknown) => {
        console.error('Showing the suggestions for the search failed:', err);
      });
    };
    if (now) {
      send();
    } else {
      cancelPause = schedule(send, TYPING_PAUSE_MS);
    }
  }

  /**
   * Asks for a new list when the shown one is no longer for the text
   * up to the caret. A key, a click or a selection may have moved the
   * caret without changing the text.
   *
   * It does nothing while a list is being asked for: the key that
   * typed a letter also ends with a `keyup`, and the list for that
   * letter is on its way.
   */
  function followCaret(): void {
    if (
      shownFor !== null &&
      !isCurrent() &&
      cancelPause === null &&
      underWay === null
    ) {
      ask(false);
    }
  }

  /**
   * Writes a row of the shown list into the box. The caller has
   * checked `isCurrent()`.
   */
  function pick(row: number): void {
    const writes = rows[row].getAttribute('data-writes') ?? '';
    const caret = input.selectionStart ?? input.value.length;
    const after = textAfterPick(writes, input.value, caret);
    hide();
    input.value = after.value;
    input.setSelectionRange(after.caret, after.caret);
    // A picked field (`country:`) is followed by its values at once.
    // Every other row writes a finished term, which ends in a space:
    // the server suggests nothing after one, so nothing is asked.
    if (!writes.endsWith(' ')) {
      ask(true);
    }
  }

  input.addEventListener('input', () => ask(false));

  input.addEventListener('keydown', (event) => {
    // While a text is composed (by an input method) or with a
    // modifier, a key means something else (Shift and an arrow key
    // select text).
    if (
      event.isComposing ||
      event.altKey ||
      event.ctrlKey ||
      event.metaKey ||
      event.shiftKey
    ) {
      return;
    }
    switch (event.key) {
      case 'ArrowDown':
      case 'ArrowUp':
        if (isCurrent()) {
          event.preventDefault();
          const step = event.key === 'ArrowDown' ? 1 : -1;
          setActive(steppedRow(active, rows.length, step), true);
        } else if (shownFor !== null || event.key === 'ArrowDown') {
          // No list is shown for the text as it is now. Ask for one at
          // once, without the pause. ArrowUp does this only in place
          // of an older list; ArrowDown also opens a list when none is
          // shown.
          if (typed() !== null) {
            event.preventDefault();
          }
          ask(true);
        }
        break;
      case 'Enter':
        if (isCurrent() && active !== null) {
          // Enter picks the row; the next Enter runs the search.
          event.preventDefault();
          pick(active);
        } else {
          close();
        }
        break;
      case 'Escape':
        if (shownFor !== null) {
          event.preventDefault();
        }
        close();
        break;
    }
  });

  input.addEventListener('keyup', followCaret);
  input.addEventListener('click', followCaret);
  // A selection made with the mouse ends with no `click` when the
  // button is released outside the box.
  input.addEventListener('select', followCaret);

  input.addEventListener('blur', close);

  /** The row of the shown list that an event of the mouse is on. */
  const rowOf = (event: Event): number | null => {
    const row = (event.target as Element | null)?.closest<HTMLElement>(ROW);
    const n = row ? rows.indexOf(row) : -1;
    return n < 0 ? null : n;
  };
  // Pressing the mouse on the list would take the focus from the box,
  // which closes the list before the click arrives.
  anchor.addEventListener('mousedown', (event) => event.preventDefault());
  anchor.addEventListener('click', (event) => {
    const row = rowOf(event);
    if (row !== null && isCurrent()) {
      pick(row);
    }
  });
  anchor.addEventListener('mousemove', (event) => {
    const row = rowOf(event);
    if (row !== null && row !== active && isCurrent()) {
      setActive(row, false);
    }
  });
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
