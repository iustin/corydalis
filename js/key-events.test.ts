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

import { isBrowserKey } from './key-events.ts';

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
