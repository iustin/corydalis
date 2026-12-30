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

import assert from 'node:assert/strict';
import { describe, it } from 'node:test';

import { JSDOM } from 'jsdom';

import { isBrowserKey, isModifierAlone, isTyping } from './key-events.ts';

const { window: win } = new JSDOM('');

function press(key: string, init: KeyboardEventInit = {}): KeyboardEvent {
  return new win.KeyboardEvent('keydown', { key, ...init });
}

describe('isBrowserKey', () => {
  it('leaves plain and shifted keys to the page', () => {
    for (const key of ['b', 'f', 'F', '/', '[', '0', 'ArrowLeft']) {
      assert.equal(isBrowserKey(press(key)), false, key);
    }
    assert.equal(isBrowserKey(press('B', { shiftKey: true })), false);
    // As on a Swiss keyboard.
    assert.equal(isBrowserKey(press('/', { shiftKey: true })), false);
  });

  it('leaves the combinations with a modifier to the browser', () => {
    for (const key of ['r', 'R', '0', 'ArrowLeft', ' ', 'Home']) {
      for (const modifier of ['ctrlKey', 'altKey', 'metaKey']) {
        const event = press(key, { [modifier]: true });
        assert.equal(isBrowserKey(event), true, `${modifier} ${key}`);
      }
    }
    // The zoom of the browser.
    assert.equal(isBrowserKey(press('+', { ctrlKey: true })), true);
    assert.equal(isBrowserKey(press('[', { metaKey: true })), true);
  });

  it('leaves the function keys to the browser', () => {
    for (const key of ['F1', 'F5', 'F12']) {
      assert.equal(isBrowserKey(press(key)), true, key);
    }
  });

  it('knows the signs that need a modifier to be typed', () => {
    for (const key of ['[', ']']) {
      assert.equal(isBrowserKey(press(key, { altKey: true })), false);
      assert.equal(
        isBrowserKey(press(key, { altKey: true, ctrlKey: true })),
        false,
      );
      assert.equal(isBrowserKey(press(key, { modifierAltGraph: true })), false);
      assert.equal(
        isBrowserKey(press(key, { modifierAltGraph: true, ctrlKey: true })),
        false,
      );
    }
  });
});

describe('isModifierAlone', () => {
  it('tells a modifier from a key', () => {
    for (const key of ['Shift', 'Alt', 'AltGraph', 'CapsLock', 'Fn']) {
      assert.equal(isModifierAlone(press(key)), true, key);
    }
    assert.equal(isModifierAlone(press('?', { shiftKey: true })), false);
  });
});

describe('isTyping', () => {
  /** Says whether the user types, with the focus on the given element. */
  function typingIn(html: string): boolean {
    const doc = new JSDOM(html).window.document;
    const element = doc.body.firstElementChild as HTMLElement;
    element.focus();
    assert.equal(doc.activeElement, element);
    return isTyping(doc);
  }

  it('is so in the fields that take letters', () => {
    assert.equal(typingIn('<input>'), true);
    assert.equal(typingIn('<input type="search">'), true);
    assert.equal(typingIn('<textarea></textarea>'), true);
    assert.equal(typingIn('<select><option>a</option></select>'), true);
  });

  it('is not so elsewhere', () => {
    assert.equal(typingIn('<input type="range">'), false);
    assert.equal(typingIn('<input type="checkbox">'), false);
    assert.equal(typingIn('<button>a</button>'), false);
    assert.equal(typingIn('<a href="/">a</a>'), false);
    assert.equal(isTyping(new JSDOM('<input>').window.document), false);
  });
});
