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
// box's.

import { isBrowserKey, isModifierAlone, isTyping } from './key-events.ts';

/** What a key does on a page. */
export type Shortcut = {
  key: string;
  /** What the help says that the key does. */
  label: string;
  run: () => void;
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
 * Makes Escape leave the search box, so that the keys are shortcuts
 * again. An Escape that closes the box's suggestions does only that (see
 * js/suggest.ts).
 */
export function setupSearchBoxEscape(doc: Document): void {
  doc.addEventListener('keydown', (event) => {
    if (
      event.key === 'Escape' &&
      !event.defaultPrevented &&
      !event.isComposing
    ) {
      searchBox(doc)?.blur();
    }
  });
}

/** Makes the help, a list of the shortcuts. */
function makeHelp(
  doc: Document,
  shortcuts: readonly Shortcut[],
): HTMLDialogElement {
  const help = doc.createElement('dialog');
  help.id = HELP_ID;
  const title = doc.createElement('h1');
  title.id = `${HELP_ID}-title`;
  title.textContent = 'Keyboard shortcuts';
  help.setAttribute('aria-labelledby', title.id);
  const list = doc.createElement('dl');
  for (const { key, label } of shortcuts) {
    const kbd = doc.createElement('kbd');
    kbd.textContent = key;
    const term = doc.createElement('dt');
    term.append(kbd);
    const description = doc.createElement('dd');
    description.textContent = label;
    list.append(term, description);
  }
  const hint = doc.createElement('p');
  hint.textContent = 'Any key closes this list.';
  help.append(title, list, hint);
  // A click on the backdrop has the dialog itself as its target, as does
  // one on its padding.
  help.addEventListener('click', (event) => {
    if (event.target === help) {
      help.close();
    }
  });
  doc.body.append(help);
  return help;
}

/** Sets up the shortcuts of a page. */
export function setupShortcuts(doc: Document = document): void {
  let help: HTMLDialogElement | null = null;
  const shortcuts: Shortcut[] = [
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
        help.showModal();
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
    if (help?.open) {
      help.close();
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
