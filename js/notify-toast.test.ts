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

// Runs Bootstrap's toast component in jsdom, to check that loading it on
// its own is enough: the toast shows, and its close button works.

import assert from 'node:assert/strict';
import { describe, it } from 'node:test';

import { JSDOM } from 'jsdom';

const dom = new JSDOM(
  '<!doctype html><html><body><div id="toast-container"></div></body></html>',
);
// Bootstrap uses the browser's globals; Node's own Event wouldn't do,
// as jsdom only dispatches its own events.
Object.assign(globalThis, {
  window: dom.window,
  document: dom.window.document,
  Event: dom.window.Event,
  Node: dom.window.Node,
});

// Only once the globals are set.
const { notify } = await import('./notify-toast.ts');

const container = (): HTMLElement => {
  const element = document.getElementById('toast-container');
  assert.ok(element);
  return element;
};

/** Waits until the check passes, or fails after a second. */
async function eventually(check: () => boolean, what: string): Promise<void> {
  for (let i = 0; i < 100; i++) {
    if (check()) {
      return;
    }
    await new Promise((resolve) => setTimeout(resolve, 10));
  }
  assert.fail(`timed out waiting for ${what}`);
}

describe('notify (toast component only)', () => {
  it('shows the notification in the toast container', async () => {
    notify('Rescan started', 'success');
    const toast = container().lastElementChild;
    assert.ok(toast);
    assert.equal(toast.textContent, 'Rescan started');
    await eventually(() => toast.classList.contains('show'), 'the toast');
    toast.remove();
  });

  it('removes the notification when its close button is clicked', async () => {
    notify('Rescan failed', 'danger');
    const toast = container().lastElementChild;
    assert.ok(toast);
    await eventually(() => toast.classList.contains('show'), 'the toast');
    const close = toast.querySelector<HTMLButtonElement>('[data-bs-dismiss]');
    assert.ok(close);
    close.click();
    await eventually(() => !toast.isConnected, 'the toast to go');
    assert.equal(container().childElementCount, 0);
  });
});
