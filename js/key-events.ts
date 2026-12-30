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

// Which key presses are shortcuts of the page, and which are not.

/** A single character that is neither a letter, a digit nor a space. */
const SIGN = /^[^\p{L}\p{N}\s]$/u;

/** A function key, such as F5. */
const FUNCTION_KEY = /^F\d+$/;

/**
 * Tells whether a key press is for the browser or the system, such as
 * Ctrl+R, Alt+D or F5, and so not a shortcut of the page. Shift alone
 * never makes it one, as it types the capital letters.
 *
 * Some keyboards need other modifiers to type a sign: `[` is AltGr+ü on a
 * Swiss one, and Option+5 on a Mac. Depending on the system, the browser
 * tells AltGr as such, or as Ctrl and Alt together. So a sign that was
 * typed with Alt is for the page.
 */
export function isBrowserKey(event: KeyboardEvent): boolean {
  if (event.metaKey || FUNCTION_KEY.test(event.key)) {
    return true;
  }
  if (event.getModifierState('AltGraph')) {
    return false;
  }
  if (event.altKey) {
    return !SIGN.test(event.key);
  }
  return event.ctrlKey;
}

const MODIFIER_KEYS = [
  'Shift',
  'Control',
  'Alt',
  'AltGraph',
  'Meta',
  'CapsLock',
  'Fn',
];

/** Tells whether only a modifier was pressed, maybe on the way to a key. */
export function isModifierAlone(event: KeyboardEvent): boolean {
  return MODIFIER_KEYS.includes(event.key);
}

/** The types of an `<input>` that is not for typing. */
const INPUTS_WITHOUT_TEXT = [
  'button',
  'checkbox',
  'color',
  'file',
  'image',
  'radio',
  'range',
  'reset',
  'submit',
];

/**
 * Tells whether the page's focus is where letters are typed. That
 * includes a `<select>`, where they choose an option.
 */
export function isTyping(doc: Document): boolean {
  const active = doc.activeElement;
  switch (active?.tagName) {
    case 'INPUT':
      return !INPUTS_WITHOUT_TEXT.includes((active as HTMLInputElement).type);
    case 'SELECT':
    case 'TEXTAREA':
      return true;
    default:
      return false;
  }
}
