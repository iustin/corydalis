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

// The keyboard shortcuts of all the pages but the viewer's, which has
// many keys of its own (see js/viewer-app.ts) and shares only the search
// box's. Its key to the home page goes by the same link as here.
//
// Two keys are the script's own: `/` and `?`. The others are up to the
// server: an element with a `data-shortcut` is clicked when that key is
// pressed. It can be a link or button that the page shows, such as the
// navigation bar's link to the home page, or a link that is there only
// for its key (see src/Handler/PageKeys.hs). One that also has
// `data-unavailable` does nothing on this page, and says why.

import type { Notify } from './flag-actions.ts';
import { isBrowserKey, isModifierAlone, isTyping } from './key-events.ts';

/** What a key does on a page. */
export type Shortcut = {
  key: string;
  /** What the help says that the key does. */
  label: string;
  /** Why the key does nothing on this page, if it does not. */
  unavailable?: string;
  run: () => void;
};

/** A help dialog: the parts of Bootstrap's Modal that the pages use. */
export type HelpModal = {
  toggle(): void;
  hide(): void;
};

/** What the shortcuts need from the page's script. */
export type ShortcutDeps = {
  /** Says why a key does nothing. */
  notify: Notify;
  /** Creates the help dialog (Bootstrap's Modal) for the help element. */
  helpModal: (element: HTMLElement) => HelpModal;
};

/** The id of the help, which is made when it is first shown. */
export const HELP_ID = 'shortcut-help';

/** The search box of the navigation bar, which every page has. */
function searchBox(doc: Document): HTMLInputElement | null {
  return doc.querySelector<HTMLInputElement>('input#entry');
}

/**
 * Goes to the search box, with its text selected: typing replaces the
 * search, and an arrow key keeps it, to be changed.
 */
export function goToSearchBox(doc: Document): void {
  const box = searchBox(doc);
  box?.focus();
  box?.select();
}

/**
 * Makes Escape leave a search box, so that the keys are shortcuts again.
 * That is any box for a search, as the home page and the page of a search
 * that can't be run have one of their own, but not the filter of a table.
 * An Escape that closes the box's suggestions does only that (see
 * js/suggest.ts).
 */
export function setupSearchBoxEscape(doc: Document): void {
  doc.addEventListener('keydown', (event) => {
    if (
      event.key === 'Escape' &&
      !event.defaultPrevented &&
      !event.isComposing
    ) {
      // Only the one with the focus, if any, has something to lose.
      for (const box of doc.querySelectorAll<HTMLElement>('input[name=q]')) {
        box.blur();
      }
    }
  });
}

/** The help's dialog, as the viewer's in templates/view.hamlet. */
const HELP_HTML = `
  <div class="modal-dialog modal-dialog-centered modal-dialog-scrollable">
    <div class="modal-content">
      <div class="modal-header">
        <h1 class="modal-title" id="${HELP_ID}-title">Keyboard shortcuts</h1>
        <button type="button" class="btn-close" data-bs-dismiss="modal"
          aria-label="Close"></button>
      </div>
      <div class="modal-body">
        <table width="100%"><tbody></tbody></table>
      </div>
    </div>
  </div>`;

/** Makes the help, a list of the shortcuts that do something. */
function makeHelp(doc: Document, shortcuts: readonly Shortcut[]): HTMLElement {
  const help = doc.createElement('div');
  help.id = HELP_ID;
  help.className = 'modal';
  help.tabIndex = -1;
  help.setAttribute('aria-labelledby', `${HELP_ID}-title`);
  help.innerHTML = HELP_HTML;
  const rows = help.querySelector('tbody')!;
  for (const { key, label, unavailable } of shortcuts) {
    if (unavailable !== undefined) {
      continue;
    }
    const row = rows.insertRow();
    const name = row.insertCell();
    name.className = 'keyName';
    const kbd = doc.createElement('kbd');
    kbd.textContent = key;
    name.append(kbd);
    const description = row.insertCell();
    description.className = 'keyDesc';
    description.textContent = label;
  }
  doc.body.append(help);
  return help;
}

/** The shortcuts that the page's elements have. */
function elementShortcuts(notify: Notify, doc: Document): Shortcut[] {
  return [...doc.querySelectorAll<HTMLElement>('[data-shortcut]')].map(
    (element) => {
      const { shortcut, unavailable } = element.dataset;
      return {
        key: shortcut ?? '',
        label: element.title || (element.textContent?.trim() ?? ''),
        unavailable,
        run: () => {
          if (unavailable === undefined) {
            element.click();
          } else {
            notify(unavailable, 'info');
          }
        },
      };
    },
  );
}

/** Sets up the shortcuts of a page. */
export function setupShortcuts(
  { notify, helpModal }: ShortcutDeps,
  doc: Document = document,
): void {
  let help: HTMLElement | null = null;
  let modal: HelpModal | null = null;
  const shortcuts: Shortcut[] = [
    ...elementShortcuts(notify, doc),
    {
      key: '/',
      label: 'Go to the search box',
      run: () => goToSearchBox(doc),
    },
    {
      key: '?',
      label: 'Show this list',
      run: () => {
        help ??= makeHelp(doc, shortcuts);
        modal ??= helpModal(help);
        modal.toggle();
      },
    },
  ];

  setupSearchBoxEscape(doc);
  doc.addEventListener('keydown', (event) => {
    if (
      event.defaultPrevented ||
      event.repeat ||
      event.isComposing ||
      isModifierAlone(event) ||
      isBrowserKey(event)
    ) {
      return;
    }
    if (help?.classList.contains('show')) {
      modal?.hide();
      event.preventDefault();
      return;
    }
    if (isTyping(doc)) {
      return;
    }
    const shortcut = shortcuts.find(({ key }) => key === event.key);
    if (shortcut !== undefined) {
      event.preventDefault();
      shortcut.run();
    }
  });
}
