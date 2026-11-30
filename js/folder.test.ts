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

import {
  enhanceFolderGrid,
  enhanceFolderPictureList,
  setupFolderPage,
} from './folder.ts';
import { enhanceTable } from './tablesort.ts';

/** Makes the image look loaded, with the given dimensions. */
function setNaturalSize(img: HTMLImageElement, width: number, height: number) {
  const define = (name: string, value: number | boolean) =>
    Object.defineProperty(img, name, { value, configurable: true });
  define('naturalWidth', width);
  define('naturalHeight', height);
  define('complete', true);
}

const item = (name: string, ar: string) =>
  `<a class="grid-item" style="--ar: ${ar}"><img alt="${name}"></a>`;

const GRID = `
<div id="folder-grid">
  <section id="sub-1"><div class="grid">${item('a', '1.5000')}${item('b', '1.5000')}</div></section>
  <section id="sub-2"><div class="grid">${item('c', '1.5000')}</div></section>
</div>`;

function gridPage(html: string = GRID) {
  const dom = new JSDOM(`<body>${html}</body>`);
  const doc = dom.window.document;
  const img = (name: string) => {
    const el = doc.querySelector<HTMLImageElement>(`img[alt="${name}"]`);
    assert.ok(el, name);
    return el;
  };
  /** The aspect ratio that the item of an image declares. */
  const ar = (name: string) =>
    img(name)
      .closest<HTMLElement>('.grid-item')
      ?.style.getPropertyValue('--ar');
  const load = (name: string, width: number, height: number) => {
    setNaturalSize(img(name), width, height);
    img(name).dispatchEvent(new dom.window.Event('load'));
  };
  return { dom, doc, img, ar, load };
}

describe('enhanceFolderGrid', () => {
  it('corrects the pictures already loaded, in every sub-folder', () => {
    const p = gridPage();
    setNaturalSize(p.img('a'), 200, 300);
    setNaturalSize(p.img('c'), 400, 100);
    enhanceFolderGrid(p.doc);
    assert.equal(p.ar('a'), '0.6667');
    assert.equal(p.ar('b'), '1.5000');
    assert.equal(p.ar('c'), '4.0000');
  });

  it('corrects the others as they load', () => {
    const p = gridPage();
    enhanceFolderGrid(p.doc);
    assert.equal(p.ar('b'), '1.5000');
    p.load('b', 300, 300);
    assert.equal(p.ar('b'), '1.0000');
    p.load('c', 300, 100);
    assert.equal(p.ar('c'), '3.0000');
  });

  it('keeps a declared aspect ratio that the picture has', () => {
    const p = gridPage();
    enhanceFolderGrid(p.doc);
    p.load('a', 1024, 683);
    assert.equal(p.ar('a'), '1.5000');
  });

  it('does nothing on a page without the grid', () => {
    const p = gridPage(`<div class="grid">${item('a', '1.5000')}</div>`);
    enhanceFolderGrid(p.doc);
    p.load('a', 300, 300);
    assert.equal(p.ar('a'), '1.5000');
  });
});

/** A row as the page has it: the sub-folder sorts by its place. */
const row = (
  name: string,
  sub: string,
  subName: string,
  taken: string,
  camera = 'A',
) =>
  `<tr data-sub="${sub}"><td></td><td>${name}</td>
     <td data-sort="${sub.replace('sub-', '')}">${subName}</td>
     <td>${taken}</td><td>${camera}</td></tr>`;

const MENU = `
<ul class="jump-menu">
  <li><a href="#sub-1">Top level</a></li>
  <li><a href="#sub-2">walk</a></li>
  <li><a href="#sub-3">evening</a></li>
</ul>`;

/** The list of a folder: sorted, and so grouped, by sub-folder. */
const LIST = (menu = MENU, sortlist = '[[2,0],[3,0]]') => `
${menu}
<table id="imagelist" class="sortable" data-sortlist="${sortlist}">
  <thead>
    <tr>
      <th class="sorter-false filter-false"></th>
      <th class="sorter-text">Name</th>
      <th class="sorter-text group-text">Sub-folder</th>
      <th class="sorter-text">Taken</th>
      <th class="sorter-text group-text">Camera</th>
    </tr>
  </thead>
  <tbody>
    ${row('arrival', 'sub-1', 'Top level', '2024-07-11 08:00')}
    ${row('w1', 'sub-2', 'walk', '2024-07-11 15:00', 'B')}
    ${row('e1', 'sub-3', 'evening', '2024-07-12 09:00')}
    ${row('e2', 'sub-3', 'evening', '2024-07-12 10:00', 'B')}
    ${row('w2', 'sub-2', 'walk', '2024-07-13 09:00', 'B')}
  </tbody>
</table>`;

function listPage(
  html: string = LIST(),
  url = 'http://localhost/folder/x/list',
) {
  const dom = new JSDOM(`<body>${html}</body>`, { url });
  const doc = dom.window.document;
  /** The elements scrolled to, as their text. */
  const scrolled: string[] = [];
  dom.window.Element.prototype.scrollIntoView = function () {
    scrolled.push((this.textContent ?? '').replace(/\s+/g, ' ').trim());
  };
  const setup = () => {
    const table = doc.querySelector('table');
    if (table !== null) enhanceTable(table);
    enhanceFolderPictureList(doc);
  };
  const click = (selector: string) => {
    const el = doc.querySelector<HTMLElement>(selector);
    assert.ok(el, selector);
    el.click();
  };
  const type = (column: number, text: string) => {
    const input = doc.querySelector<HTMLInputElement>(
      `tr.filter-row td:nth-child(${column}) input`,
    );
    assert.ok(input, `filter of column ${column}`);
    input.value = text;
    input.dispatchEvent(new dom.window.Event('input'));
  };
  return { dom, doc, scrolled, setup, click, type };
}

describe('enhanceFolderPictureList', () => {
  it('scrolls to the header of a sub-folder when the table groups by it', () => {
    const p = listPage();
    p.setup();
    assert.deepEqual(p.scrolled, []);
    p.click('.jump-menu a[href="#sub-3"]');
    assert.deepEqual(p.scrolled, ['evening (2)']);
    p.click('.jump-menu a[href="#sub-2"]');
    assert.deepEqual(p.scrolled, ['evening (2)', 'walk (2)']);
  });

  it('scrolls to the first row of a sub-folder in another order', () => {
    // By date: the rows of a sub-folder are not together.
    const p = listPage(LIST(MENU, '[[3,0]]'));
    p.setup();
    p.click('.jump-menu a[href="#sub-2"]');
    assert.equal(p.scrolled.length, 1);
    assert.match(p.scrolled[0], /^w1\s*walk/);
    p.click('.jump-menu a[href="#sub-3"]');
    assert.match(p.scrolled[1], /^e1\s*evening/);
  });

  it('has the sub-folders in the order of their places, not of their names', () => {
    const p = listPage();
    p.setup();
    const groups = [...p.doc.querySelectorAll('tr.group-header')].map((tr) =>
      (tr.textContent ?? '').trim(),
    );
    assert.deepEqual(groups, ['Top level (1)', 'walk (2)', 'evening (2)']);
  });

  it('goes by the order that the table has now', () => {
    const p = listPage();
    p.setup();
    // By date, the latest first: the sub-folder's last picture is its
    // first row.
    const taken = p.doc.querySelector<HTMLElement>(
      'thead th:nth-child(4) button',
    );
    assert.ok(taken);
    const th = taken.closest('th');
    for (let i = 0; i < 3; i++) {
      if (th?.getAttribute('aria-sort') === 'descending') break;
      taken.click();
    }
    assert.equal(th?.getAttribute('aria-sort'), 'descending');
    p.click('.jump-menu a[href="#sub-2"]');
    assert.equal(p.scrolled.length, 1);
    assert.match(p.scrolled[0], /^w2\s*walk/);
  });

  it("scrolls to another column's group header only right above the row", () => {
    // By camera: A has arrival and e1, B has w1, e2 and w2.
    const p = listPage(LIST(MENU, '[[4,0],[3,0]]'));
    p.setup();
    // The first row of "walk" starts the group of its camera.
    p.click('.jump-menu a[href="#sub-2"]');
    assert.deepEqual(p.scrolled, ['B (3)']);
    // The first row of "evening" is inside the group of its camera.
    p.click('.jump-menu a[href="#sub-3"]');
    assert.match(p.scrolled[1], /^e1\s*evening/);
  });

  it('opens the sub-folder that the address names, when arriving', () => {
    const p = listPage(LIST(), 'http://localhost/folder/x/list#sub-2');
    p.setup();
    assert.deepEqual(p.scrolled, ['walk (2)']);
  });

  it('follows the address when it changes', () => {
    const p = listPage();
    p.setup();
    p.dom.reconfigure({ url: 'http://localhost/folder/x/list#sub-3' });
    p.dom.window.dispatchEvent(new p.dom.window.Event('hashchange'));
    assert.deepEqual(p.scrolled, ['evening (2)']);
  });

  it('ignores a fragment that names no sub-folder', () => {
    for (const fragment of ['#sub-9', '#sub-', '#untracked', '#sub-1x', '']) {
      const p = listPage(LIST(), `http://localhost/folder/x/list${fragment}`);
      p.setup();
      assert.deepEqual(p.scrolled, [], fragment);
    }
  });

  it("doesn't scroll to a sub-folder none of whose rows is shown", (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = listPage();
    p.setup();
    // The table's filter of the names, which waits for the typing to end.
    p.type(2, 'e');
    t.mock.timers.tick(1000);
    p.click('.jump-menu a[href="#sub-2"]');
    assert.deepEqual(p.scrolled, []);
    p.click('.jump-menu a[href="#sub-3"]');
    assert.deepEqual(p.scrolled, ['evening (2)']);
  });

  it('does nothing without the menu, or without the table', () => {
    const noMenu = listPage(LIST(''), 'http://localhost/folder/x/list#sub-2');
    noMenu.setup();
    assert.deepEqual(noMenu.scrolled, []);
    const noTable = listPage(MENU, 'http://localhost/folder/x#sub-2');
    noTable.setup();
    noTable.click('.jump-menu a[href="#sub-3"]');
    assert.deepEqual(noTable.scrolled, []);
  });
});

describe('setupFolderPage', () => {
  it('sets up the grid and the list of a page that is ready', () => {
    const p = gridPage(GRID + LIST());
    const scrolled: Element[] = [];
    p.dom.window.Element.prototype.scrollIntoView = function () {
      scrolled.push(this);
    };
    const table = p.doc.querySelector('table');
    assert.ok(table);
    enhanceTable(table);
    setupFolderPage(p.doc);
    p.load('a', 300, 300);
    assert.equal(p.ar('a'), '1.0000');
    p.doc.querySelector<HTMLElement>('.jump-menu a[href="#sub-3"]')?.click();
    assert.equal(scrolled.length, 1);
  });
});
