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

import { HELP_ID, setupShortcuts } from './shortcuts.ts';

/** A page with the search box and a filter of its own. */
const PAGE = `
  <nav><form><input type="text" name="q" id="entry" value="rome 2018"></form></nav>
  <input type="search" id="filter">
  <p>Content</p>`;

/** Loads a page and sets up its shortcuts. */
function load(html = PAGE) {
  const { window: win } = new JSDOM(html, { url: 'https://cory.example/' });
  const doc = win.document;
  // jsdom has dialogs, but can't open or close them.
  const dialogs = win.HTMLDialogElement.prototype;
  dialogs.showModal = function (this: HTMLDialogElement) {
    this.open = true;
  };
  dialogs.close = function (this: HTMLDialogElement) {
    this.open = false;
  };
  const notices: string[] = [];
  setupShortcuts((text, kind) => notices.push(`${kind}: ${text}`), doc);
  return {
    win,
    doc,
    notices,
    entry: doc.getElementById('entry') as HTMLInputElement,
    filter: doc.getElementById('filter') as HTMLInputElement,
    /** Whether the help is shown. */
    helped: () =>
      doc.querySelector<HTMLDialogElement>(`#${HELP_ID}`)?.open ?? false,
    /** Presses a key where the focus is; says if the page handled it. */
    key(key: string, init: KeyboardEventInit = {}): boolean {
      const event = new win.KeyboardEvent('keydown', {
        key,
        bubbles: true,
        cancelable: true,
        ...init,
      });
      (doc.activeElement ?? doc.body).dispatchEvent(event);
      return event.defaultPrevented;
    },
  };
}

describe('the search box', () => {
  it('gets the focus, with its text selected', () => {
    const page = load();
    assert.equal(page.key('/'), true);
    assert.equal(page.doc.activeElement, page.entry);
    assert.equal(page.entry.selectionStart, 0);
    assert.equal(page.entry.selectionEnd, 'rome 2018'.length);
  });

  it('takes a slash as text', () => {
    const page = load();
    page.entry.focus();
    assert.equal(page.key('/'), false);
    page.filter.focus();
    assert.equal(page.key('/'), false);
    assert.equal(page.doc.activeElement, page.filter);
  });

  it('is left with Escape', () => {
    const page = load();
    page.key('/');
    page.key('Escape');
    assert.equal(page.doc.activeElement, page.doc.body);
  });

  it('keeps an Escape that closed its suggestions', () => {
    const page = load();
    page.entry.addEventListener('keydown', (e) => e.preventDefault(), {
      once: true,
    });
    page.key('/');
    page.key('Escape');
    assert.equal(page.doc.activeElement, page.entry);
    page.key('Escape');
    assert.equal(page.doc.activeElement, page.doc.body);
  });

  it('is not left by an Escape that ends an unfinished character', () => {
    const page = load();
    page.entry.focus();
    page.key('Escape', { isComposing: true });
    assert.equal(page.doc.activeElement, page.entry);
  });

  it('is left with Escape also if it is a box of the page itself', () => {
    const page = load(`${PAGE}<input type="text" name="q" id="again">`);
    page.doc.getElementById('again')!.focus();
    // Text, until then.
    assert.equal(page.key('?'), false);
    page.key('Escape');
    assert.equal(page.doc.activeElement, page.doc.body);
    assert.equal(page.key('?'), true);
  });

  it('is not the filter of a table, which Escape does not leave', () => {
    const page = load();
    page.filter.focus();
    page.key('Escape');
    assert.equal(page.doc.activeElement, page.filter);
  });
});

describe('the help', () => {
  it('lists the keys', () => {
    const page = load();
    assert.equal(page.helped(), false);
    assert.equal(page.key('?', { shiftKey: true }), true);
    assert.equal(page.helped(), true);
    const keys = page.doc.querySelectorAll(`#${HELP_ID} kbd`);
    assert.deepEqual(
      [...keys].map((kbd) => kbd.textContent),
      ['/', '?'],
    );
  });

  it('closes with any key, which does nothing else', () => {
    const page = load();
    page.key('?');
    // On the way to a capital letter or a sign.
    assert.equal(page.key('Shift'), false);
    assert.equal(page.helped(), true);
    // The browser reloads the page.
    assert.equal(page.key('r', { ctrlKey: true }), false);
    assert.equal(page.helped(), true);
    assert.equal(page.key('/'), true);
    assert.equal(page.helped(), false);
    assert.notEqual(page.doc.activeElement, page.entry);
  });

  it('is made once', () => {
    const page = load();
    page.key('?');
    page.key('?');
    page.key('?');
    assert.equal(page.helped(), true);
    assert.equal(page.doc.querySelectorAll('dialog').length, 1);
  });

  it('closes with a click outside it', () => {
    const page = load();
    page.key('?');
    const help = page.doc.getElementById(HELP_ID)!;
    help.querySelector('dl')!.click();
    assert.equal(page.helped(), true);
    help.click();
    assert.equal(page.helped(), false);
  });
});

describe('keys that are no shortcuts', () => {
  it('are left alone', () => {
    const page = load();
    assert.equal(page.key('q'), false);
    assert.equal(page.key('/', { ctrlKey: true }), false);
    assert.equal(page.key('/', { isComposing: true }), false);
    assert.equal(page.key('/', { repeat: true }), false);
    // One that a part of the page has used.
    page.doc.body.addEventListener('keydown', (e) => e.preventDefault());
    page.key('/');
    assert.equal(page.doc.activeElement, page.doc.body);
  });
});

describe("the page's own keys", () => {
  const KEYS = `${PAGE}
    <nav hidden>
      <a data-shortcut="b" href="/grid"> As a grid
      </a>
      <a data-shortcut="B" href="/folder">The folder</a>
      <span data-shortcut="v" data-unavailable="No pictures">One by one</span>
    </nav>
    <button type="button" data-shortcut="a" title="Flag the picture"
      >Flag</button>`;

  /** Loads the page, and notes what is clicked in it. */
  function loadKeys() {
    const page = load(KEYS);
    const clicks: string[] = [];
    page.doc.body.addEventListener('click', (event) => {
      event.preventDefault();
      clicks.push((event.target as HTMLElement).dataset.shortcut ?? '');
    });
    return { ...page, clicks };
  }

  it('click their elements', () => {
    const page = loadKeys();
    assert.equal(page.key('b'), true);
    assert.equal(page.key('B', { shiftKey: true }), true);
    assert.equal(page.key('a'), true);
    assert.deepEqual(page.clicks, ['b', 'B', 'a']);
    assert.deepEqual(page.notices, []);
  });

  it('are text in a field', () => {
    const page = loadKeys();
    page.filter.focus();
    assert.equal(page.key('b'), false);
    assert.deepEqual(page.clicks, []);
  });

  it('say why they do nothing', () => {
    const page = loadKeys();
    assert.equal(page.key('v'), true);
    assert.deepEqual(page.clicks, []);
    assert.deepEqual(page.notices, ['info: No pictures']);
  });

  it('are in the help if they do something', () => {
    const page = loadKeys();
    page.key('?');
    const texts = (what: string) =>
      [...page.doc.querySelectorAll(`#${HELP_ID} ${what}`)].map(
        (element) => element.textContent,
      );
    assert.deepEqual(texts('kbd'), ['b', 'B', 'a', '/', '?']);
    assert.deepEqual(texts('dd').slice(0, 3), [
      'As a grid',
      'The folder',
      'Flag the picture',
    ]);
  });
});
