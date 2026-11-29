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

import { enhanceFolderCovers, setupFolderFilters } from './folders.ts';

const tile = (name: string, kind: string, pics: number, folded = false) =>
  `<a class="folder-tile${folded ? ' folded' : ''}"${folded ? ' hidden' : ''}
      data-name="${name}" data-kind="${kind}" data-pics="${pics}">${name}</a>`;

/** A covers view as rendered: two months, the second with folded folders. */
const COVERS = `
<input id="folder-filter" type="search">
<button class="jump-toggle">Jump to</button>
<div class="kind-chips">
  <button data-kind="getaway" aria-pressed="false">Getaways</button>
  <button data-kind="birthday" aria-pressed="false">Birthdays</button>
  <button data-kind="noevent" aria-pressed="false">Day-to-day</button>
</div>
<div id="folder-filter-status" hidden>
  <span class="filter-count"></span>
  <button class="filter-clear">Clear</button>
</div>
<div id="folder-covers">
  <div class="cover-grid">
    ${tile('2024-01-05 Zürich', 'getaway', 60)}
    ${tile('2024-01-20', 'noevent', 3)}
  </div>
  <div class="cover-grid">
    ${tile('2024-02-03 Gala 40', 'birthday', 1200)}
    <a class="folder-tile rest-tile">2 day-to-day</a>
    ${tile('2024-02-10 Zurich lake', 'noevent', 4, true)}
    ${tile('2024-02-11', 'noevent', 5, true)}
  </div>
</div>`;

function page(html: string = COVERS) {
  const dom = new JSDOM(`<body>${html}</body>`);
  const doc = dom.window.document;
  const input = doc.querySelector<HTMLInputElement>('#folder-filter');
  const type = (text: string) => {
    assert.ok(input);
    input.value = text;
    input.dispatchEvent(new dom.window.Event('input'));
  };
  const click = (selector: string) => {
    const el = doc.querySelector<HTMLElement>(selector);
    assert.ok(el, selector);
    el.click();
  };
  /** The names of the folders shown, in the page's order. */
  const shown = () =>
    [...doc.querySelectorAll<HTMLElement>('.folder-tile[data-name]')]
      .filter((el) => !el.hidden)
      .map((el) => el.dataset.name);
  const flat = () =>
    doc.getElementById('folder-covers')?.classList.contains('flat');
  const status = () => {
    const el = doc.getElementById('folder-filter-status');
    assert.ok(el);
    return el.hidden
      ? null
      : (el.querySelector('.filter-count')?.textContent ?? '');
  };
  return { dom, doc, input, type, click, shown, flat, status };
}

const UNFILTERED = ['2024-01-05 Zürich', '2024-01-20', '2024-02-03 Gala 40'];

describe('enhanceFolderCovers', () => {
  it('leaves the page as rendered without a filter', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    assert.deepEqual(p.shown(), UNFILTERED);
    assert.equal(p.flat(), false);
    assert.equal(p.status(), null);
  });

  it('shows the folders matching the name, folded ones too', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('zurich');
    assert.deepEqual(p.shown(), [
      '2024-01-05 Zürich',
      '2024-02-10 Zurich lake',
    ]);
    assert.equal(p.flat(), true);
    assert.equal(p.status(), '2 of 5 folders · 64 pictures');
  });

  it('says so when no folder matches', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('nothing like this');
    assert.deepEqual(p.shown(), []);
    assert.equal(p.status(), 'No match among 5 folders');
  });

  it('goes back to the page as rendered when the box is emptied', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('zurich');
    p.type(' ');
    assert.deepEqual(p.shown(), UNFILTERED);
    assert.equal(p.flat(), false);
    assert.equal(p.status(), null);
  });

  it('shows the folders of the kinds chosen', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.click('[data-kind=noevent]');
    assert.deepEqual(p.shown(), [
      '2024-01-20',
      '2024-02-10 Zurich lake',
      '2024-02-11',
    ]);
    assert.equal(p.flat(), true);
    assert.equal(
      p.doc.querySelector('[data-kind=noevent]')?.getAttribute('aria-pressed'),
      'true',
    );
    p.click('[data-kind=birthday]');
    assert.deepEqual(p.shown(), [
      '2024-01-20',
      '2024-02-03 Gala 40',
      '2024-02-10 Zurich lake',
      '2024-02-11',
    ]);
    p.click('[data-kind=noevent]');
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
    p.click('[data-kind=birthday]');
    assert.deepEqual(p.shown(), UNFILTERED);
    assert.equal(p.flat(), false);
  });

  it('combines the name and the kinds', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('zurich');
    p.click('[data-kind=noevent]');
    assert.deepEqual(p.shown(), ['2024-02-10 Zurich lake']);
    assert.equal(p.status(), '1 of 5 folders · 4 pictures');
  });

  it('clears the name and the kinds at once', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('zurich');
    p.click('[data-kind=noevent]');
    p.click('.filter-clear');
    assert.equal(p.input?.value, '');
    assert.equal(
      p.doc.querySelectorAll('.kind-chips [aria-pressed=true]').length,
      0,
    );
    assert.deepEqual(p.shown(), UNFILTERED);
    assert.equal(p.status(), null);
  });

  it('turns off jumping to a group while filtering', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    const jump = p.doc.querySelector<HTMLButtonElement>('.jump-toggle');
    assert.ok(jump);
    assert.equal(jump.disabled, false);
    p.type('a');
    assert.equal(jump.disabled, true);
    p.type('');
    assert.equal(jump.disabled, false);
  });

  it('applies a name that the box already holds', () => {
    const p = page();
    assert.ok(p.input);
    p.input.value = 'gala';
    enhanceFolderCovers(p.doc);
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
  });

  it('applies a name that the browser fills in on the way back', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    assert.ok(p.input);
    p.input.value = 'gala';
    p.dom.window.dispatchEvent(new p.dom.window.Event('pageshow'));
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
  });

  it('works without the kinds, the status and the jump button', () => {
    const p = page(`
      <input id="folder-filter" type="search">
      <div id="folder-covers">${tile('a', 'noevent', 1)}${tile('b', 'noevent', 1)}</div>`);
    enhanceFolderCovers(p.doc);
    p.type('b');
    assert.deepEqual(p.shown(), ['b']);
  });

  it('does nothing on a page without covers', () => {
    const p = page('<input id="folder-filter" type="search"><p>text</p>');
    enhanceFolderCovers(p.doc);
    p.type('b');
    assert.equal(p.doc.querySelector('.flat'), null);
  });
});

describe('setupFolderFilters', () => {
  it('sets up the page at once when it is ready', () => {
    const p = page();
    setupFolderFilters(p.doc);
    p.type('gala');
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
  });
});
