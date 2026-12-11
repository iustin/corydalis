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

// The page of a folder's event under Curate (Handler/Events.hs): it
// shows the folder's corydalis.yaml, and the fields it is made of:
//
//   <form id="event-draft" data-yaml-url="URL">     (the file for the fields)
//     <select id="event-kind">...</select>          (a kind keyword, or day-to-day)
//     <input id="event-name">
//     <fieldset id="event-people">
//       <input type="checkbox" class="event-person" value="NAME">...
//       <input id="event-more-people">              (more people, comma separated)
//     </fieldset>
//   </form>
//   <span id="event-target">'PATH'</span>            (where to save the file)
//   <button id="event-copy-target">...</button>
//   <pre id="event-yaml">...</pre>
//   <button id="event-copy">Copy</button>
//   <pre id="event-command">...</pre>                (a shell command writing
//   <button id="event-copy-command">...</button>      the file; not always there)
//
// As the fields change, this gets the file for them, and the command, from
// the server (the only writer of both), and it copies the file, its path,
// or the command.

import { type RequestEnv, getJSON, requestFailureMessage } from './http.ts';
import type { ToastKind } from './toast.ts';

/** Shows a notification, see js/notify.ts. */
export type Notify = (text: string, kind: ToastKind) => void;

/** The part of the clipboard this uses; replaceable in the tests. */
export type Clipboard = Pick<globalThis.Clipboard, 'writeText'>;

/** The kind keyword of a day-to-day folder. */
export const DAY_TO_DAY = 'day-to-day';

/** How long to wait for more changes before getting the file, in ms. */
export const UPDATE_DELAY = 150;

/** The parts of the page this works with. */
export type DraftPage = {
  form: HTMLFormElement;
  yamlUrl: string;
  kind: HTMLSelectElement;
  name: HTMLInputElement;
  people: HTMLFieldSetElement;
  morePeople: HTMLInputElement;
  target: HTMLElement;
  copyTarget: HTMLButtonElement;
  yaml: HTMLElement;
  copy: HTMLButtonElement;
  /** The command writing the file, and its button; null if not shown. */
  command: { text: HTMLElement; copy: HTMLButtonElement } | null;
};

/** The server's reply for the fields (see getCurateFolderEventYamlR). */
type DraftReply = { yaml: string; command: string | null };

/**
 * Finds the parts of the page, see the top of this file: null on other
 * pages (without the form), and on a page that lacks a part (logged);
 * the command and its button are both there, or neither.
 */
export function findDraftPage(doc: Document): DraftPage | null {
  const form = doc.getElementById('event-draft');
  if (form === null) {
    return null;
  }
  const kind = doc.getElementById('event-kind');
  const name = doc.getElementById('event-name');
  const people = doc.getElementById('event-people');
  const morePeople = doc.getElementById('event-more-people');
  const target = doc.getElementById('event-target');
  const copyTarget = doc.getElementById('event-copy-target');
  const yaml = doc.getElementById('event-yaml');
  const copy = doc.getElementById('event-copy');
  const command = doc.getElementById('event-command');
  const commandButton = doc.getElementById('event-copy-command');
  const win = doc.defaultView;
  if (
    win === null ||
    !(form instanceof win.HTMLFormElement) ||
    form.dataset.yamlUrl === undefined ||
    !(kind instanceof win.HTMLSelectElement) ||
    !(name instanceof win.HTMLInputElement) ||
    !(people instanceof win.HTMLFieldSetElement) ||
    !(morePeople instanceof win.HTMLInputElement) ||
    target === null ||
    !(copyTarget instanceof win.HTMLButtonElement) ||
    yaml === null ||
    !(copy instanceof win.HTMLButtonElement) ||
    (command === null) !== (commandButton === null) ||
    (commandButton !== null &&
      !(commandButton instanceof win.HTMLButtonElement))
  ) {
    console.error('The event page lacks some of its parts');
    return null;
  }
  return {
    form,
    yamlUrl: form.dataset.yamlUrl,
    kind,
    name,
    people,
    morePeople,
    target,
    copyTarget,
    yaml,
    copy,
    command:
      command !== null && commandButton instanceof win.HTMLButtonElement
        ? { text: command, copy: commandButton }
        : null,
  };
}

/**
 * The URL of the file for the page's fields: the kind, the name, the
 * checked people and the other people (see getCurateFolderEventYamlR).
 */
export function draftUrl(page: DraftPage): string {
  const params = new URLSearchParams();
  params.set('kind', page.kind.value);
  params.set('name', page.name.value);
  for (const box of page.people.querySelectorAll<HTMLInputElement>(
    '.event-person',
  )) {
    if (box.checked) {
      params.append('people', box.value);
    }
  }
  params.set('more', page.morePeople.value);
  return `${page.yamlUrl}?${params.toString()}`;
}

/**
 * Whether the file shown, and the command, are not (yet) those of the
 * fields.
 */
export function isStale(page: DraftPage): boolean {
  return page.yaml.dataset.stale !== undefined;
}

function setStale(page: DraftPage, stale: boolean): void {
  if (stale) {
    page.yaml.dataset.stale = '';
  } else {
    delete page.yaml.dataset.stale;
  }
  page.yaml.classList.toggle('opacity-50', stale);
  page.command?.text.classList.toggle('opacity-50', stale);
}

/** Shows the file of the fields, as they change. */
export type DraftUpdater = {
  /**
   * Notes a change of the fields: disables the name and people of a
   * day-to-day folder (its file has only its kind), and, if the fields
   * now ask for another file than the last asked for, gets it once the
   * fields stop changing for a moment (the file shown is stale until
   * then, and the reply to an earlier request is no longer shown).
   */
  changed(): void;
  /**
   * Gets the file now, if a change waits for it; resolves once the file
   * shown is the one of the fields (also after changes made meanwhile),
   * or getting it failed (said, and the file stays stale). Never
   * rejects.
   */
  settled(): Promise<void>;
};

/**
 * Makes the page's updater; env is for the requests (the tests' fetch).
 * The file shown at first is the one of the fields as they are (the
 * server's).
 */
export function draftUpdater(
  page: DraftPage,
  notify: Notify,
  env: RequestEnv = {},
): DraftUpdater {
  let timer: ReturnType<typeof setTimeout> | undefined;
  // The URL of the file last asked for (shown, or waited for).
  let wanted = draftUrl(page);
  // The number of the last change of the file asked for: only the reply
  // to a request made after it is shown.
  let last = 0;
  let pending: Promise<void> = Promise.resolve();
  const fetchNow = (): void => {
    clearTimeout(timer);
    timer = undefined;
    const request = last;
    pending = getJSON<DraftReply>(wanted, env).then(
      (reply) => {
        if (request === last) {
          page.yaml.textContent = reply.yaml;
          if (page.command !== null) {
            page.command.text.textContent = reply.command ?? '';
          }
          setStale(page, false);
        }
      },
      (err: unknown) => {
        if (request === last) {
          console.error('Getting the corydalis.yaml failed:', err);
          notify(
            requestFailureMessage('update the corydalis.yaml', err),
            'danger',
          );
        }
      },
    );
  };
  const settled = (): Promise<void> => {
    if (timer !== undefined) {
      fetchNow();
    }
    const waited = pending;
    // A change meanwhile asks for another file: wait for that one too.
    return waited.then(() =>
      timer !== undefined || waited !== pending ? settled() : undefined,
    );
  };
  return {
    changed() {
      const dayToDay = page.kind.value === DAY_TO_DAY;
      page.name.disabled = dayToDay;
      page.people.disabled = dayToDay;
      const url = draftUrl(page);
      if (url === wanted) {
        return;
      }
      wanted = url;
      last++;
      setStale(page, true);
      clearTimeout(timer);
      timer = setTimeout(fetchNow, UPDATE_DELAY);
    },
    settled,
  };
}

/**
 * Copies the page's file, unless it is stale (getting it failed), see
 * copyText. The promise never rejects.
 */
export function copyDraft(
  page: DraftPage,
  notify: Notify,
  clipboard: Clipboard | undefined,
): Promise<void> {
  return copyFresh(page, page.yaml, 'the corydalis.yaml', notify, clipboard);
}

/**
 * Copies the command writing the page's file, if the page has it, unless
 * it is stale (getting it failed), see copyText. The promise never rejects.
 */
export function copyCommand(
  page: DraftPage,
  notify: Notify,
  clipboard: Clipboard | undefined,
): Promise<void> {
  if (page.command === null) {
    return Promise.resolve();
  }
  return copyFresh(page, page.command.text, 'the command', notify, clipboard);
}

/**
 * Copies an element made from the file of the fields (named by what),
 * unless that file is stale (getting it failed), see copyText. The
 * promise never rejects.
 */
function copyFresh(
  page: DraftPage,
  element: HTMLElement,
  what: string,
  notify: Notify,
  clipboard: Clipboard | undefined,
): Promise<void> {
  if (isStale(page)) {
    notify(
      `Not copying ${what}, as getting the one of the fields failed: change a field to try again.`,
      'danger',
    );
    return Promise.resolve();
  }
  return copyText(element, what, notify, clipboard);
}

/**
 * Copies the path to save the file as, quotes included (as shown, and as
 * a triple click selects it), see copyText. The promise never rejects.
 */
export function copyTarget(
  page: DraftPage,
  notify: Notify,
  clipboard: Clipboard | undefined,
): Promise<void> {
  return copyText(page.target, 'the path', notify, clipboard);
}

/**
 * Copies the text of an element, named by what (for the notifications).
 * Without a clipboard (browsers only give one to secure pages, e.g. served
 * over HTTPS), or if copying fails, selects the element's text instead,
 * for copying by hand. The promise never rejects.
 */
function copyText(
  element: HTMLElement,
  what: string,
  notify: Notify,
  clipboard: Clipboard | undefined,
): Promise<void> {
  const text = element.textContent ?? '';
  if (clipboard === undefined) {
    selectContents(element);
    notify(
      `Copying needs a secure (HTTPS) page; ${what} is selected, to copy by hand.`,
      'warning',
    );
    return Promise.resolve();
  }
  // A promise, even if writeText throws instead of rejecting.
  return new Promise<void>((resolve) =>
    resolve(clipboard.writeText(text)),
  ).then(
    () => notify(`Copied ${what}.`, 'success'),
    (err: unknown) => {
      console.error(`Copying ${what} failed:`, err);
      selectContents(element);
      notify(
        `Couldn't copy ${what} (${String(err)}); it is selected, to copy by hand.`,
        'danger',
      );
    },
  );
}

/** Selects all the text of an element. */
function selectContents(element: HTMLElement): void {
  const doc = element.ownerDocument;
  const selection = doc.getSelection();
  if (selection === null) {
    return;
  }
  const range = doc.createRange();
  range.selectNodeContents(element);
  selection.removeAllRanges();
  selection.addRange(range);
}

/**
 * Sets up the page, if this is it: gets the file (and the command writing
 * it) as the fields change (until then, they are the server's; the form
 * doesn't let the browser restore the fields of an earlier visit), and
 * copies the file or the command on their buttons, once they are those of
 * the fields, and the file's path on its button.
 */
export function setupEventDraft(
  notify: Notify,
  doc: Document = document,
  clipboard: Clipboard | undefined = globalThis.navigator?.clipboard,
  env: RequestEnv = {},
): void {
  const page = findDraftPage(doc);
  if (page === null) {
    return;
  }
  const updater = draftUpdater(page, notify, env);
  const changed = () => updater.changed();
  page.form.addEventListener('input', changed);
  page.form.addEventListener('change', changed);
  // There is nothing to submit: Enter in a field must not reload the page.
  page.form.addEventListener('submit', (event) => event.preventDefault());
  page.copy.addEventListener('click', () => {
    void updater.settled().then(() => copyDraft(page, notify, clipboard));
  });
  page.copyTarget.addEventListener('click', () => {
    void copyTarget(page, notify, clipboard);
  });
  page.command?.copy.addEventListener('click', () => {
    void updater.settled().then(() => copyCommand(page, notify, clipboard));
  });
}
