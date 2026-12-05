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
  enhanceFolderCovers,
  enhanceFolderList,
  setupFolderFilters,
} from './folders.ts';
import { enhanceTable } from './tablesort.ts';

const tile = (name: string, kind: string, pics: number, folded = false) =>
  `<div class="folder-tile${folded ? ' folded' : ''}"${folded ? ' hidden' : ''}
      data-name="${name}" data-kind="${kind}" data-pics="${pics}"><a class="tile-link">${name}</a></div>`;

/** A covers view as rendered: two months, the second with folded folders. */
const COVERS = `
<input id="folder-filter" type="search">
<button class="jump-toggle">Jump to</button>
<div class="kind-chips">
  <button data-kind="getaway" aria-pressed="false">Getaways</button>
  <button data-kind="birthday" aria-pressed="false">Birthdays</button>
  <button data-kind="day-to-day" aria-pressed="false">Day-to-day</button>
</div>
<div id="folder-filter-status" hidden>
  <span class="filter-count"></span>
  <button class="filter-clear">Clear</button>
</div>
<div id="folder-covers">
  <div class="cover-grid">
    ${tile('2024-01-05 Zürich', 'getaway', 60)}
    ${tile('2024-01-20', 'day-to-day', 3)}
  </div>
  <div class="cover-grid">
    ${tile('2024-02-03 Gala 40', 'birthday', 1200)}
    <a class="folder-tile rest-tile">2 day-to-day</a>
    ${tile('2024-02-10 Zurich lake', 'day-to-day', 4, true)}
    ${tile('2024-02-11', 'day-to-day', 5, true)}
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
    p.click('[data-kind=day-to-day]');
    assert.deepEqual(p.shown(), [
      '2024-01-20',
      '2024-02-10 Zurich lake',
      '2024-02-11',
    ]);
    assert.equal(p.flat(), true);
    assert.equal(
      p.doc
        .querySelector('[data-kind=day-to-day]')
        ?.getAttribute('aria-pressed'),
      'true',
    );
    p.click('[data-kind=birthday]');
    assert.deepEqual(p.shown(), [
      '2024-01-20',
      '2024-02-03 Gala 40',
      '2024-02-10 Zurich lake',
      '2024-02-11',
    ]);
    p.click('[data-kind=day-to-day]');
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
    p.click('[data-kind=birthday]');
    assert.deepEqual(p.shown(), UNFILTERED);
    assert.equal(p.flat(), false);
  });

  it('combines the name and the kinds', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('zurich');
    p.click('[data-kind=day-to-day]');
    assert.deepEqual(p.shown(), ['2024-02-10 Zurich lake']);
    assert.equal(p.status(), '1 of 5 folders · 4 pictures');
  });

  it('clears the name and the kinds at once', () => {
    const p = page();
    enhanceFolderCovers(p.doc);
    p.type('zurich');
    p.click('[data-kind=day-to-day]');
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

  it('works without the kinds and the jump button', (t) => {
    const errors = t.mock.method(console, 'error', () => {});
    const p = page(`
      <input id="folder-filter" type="search">
      <div id="folder-filter-status" hidden>
        <span class="filter-count"></span>
      </div>
      <div id="folder-covers">${tile('a', 'day-to-day', 1)}${tile('b', 'day-to-day', 1)}</div>`);
    enhanceFolderCovers(p.doc);
    p.type('b');
    assert.deepEqual(p.shown(), ['b']);
    assert.equal(p.status(), '1 of 2 folders · 1 picture');
    assert.equal(errors.mock.callCount(), 0);
  });

  it('says which part of the page is missing, and does the rest', (t) => {
    const errors = t.mock.method(console, 'error', () => {});
    const p = page(`
      <input id="folder-filter" type="search">
      <div id="folder-covers">${tile('a', 'day-to-day', 1)}${tile('b', 'day-to-day', 1)}</div>`);
    enhanceFolderCovers(p.doc);
    assert.equal(errors.mock.callCount(), 1);
    assert.match(
      String(errors.mock.calls[0].arguments[0]),
      /covers view .* lacks: the status of the filters$/,
    );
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

const row = (name: string, kind: string, pics: number, day: string) =>
  `<tr data-name="${name}" data-kind="${kind}" data-pics="${pics}"
       data-month="${day.slice(0, 7)}">
     <td>${name}</td><td>${day}</td><td>${pics}</td></tr>`;

/** A list view as rendered, by date; `show` is what the switch is at. */
const LIST = (show: 'events' | 'all' | null = 'events', more = '') => `
<input id="folder-filter" type="search">
${
  show === null
    ? ''
    : `<div class="events-switch">
  <button data-show="events" class="${show === 'events' ? 'active' : ''}">Events</button>
  <button data-show="all" class="${show === 'all' ? 'active' : ''}">All</button>
</div>`
}
<ul class="jump-menu">
  <li><a href="#m2024-01">January</a></li>
  <li><a href="#m2024-02">February</a></li>
  <li><a href="#m2024-03">March</a></li>
  <li><a href="#undated">No date</a></li>
</ul>
<div id="folder-filter-status" hidden>
  <span class="filter-count"></span>
  <button class="filter-clear">Clear</button>
  <span class="filter-more" hidden>
    <span class="filter-more-count"></span>
    <button class="filter-all">Show all</button>
  </span>
</div>
<table id="folderlist" class="sortable" data-sortlist="[[1,0]]">
  <thead><tr>
    <th class="filter-false">Name</th>
    <th class="sorter-shortDate group-date-monthyear">Date</th>
    <th class="sorter-digit">Pictures</th>
  </tr></thead>
  <tbody>
    ${row('2024-01-05 Zürich', 'getaway', 60, '2024-01-05')}
    ${row('2024-01-20', 'day-to-day', 3, '2024-01-20')}
    ${row('2024-02-03 Gala 40', 'birthday', 1200, '2024-02-03')}
    ${row('2024-02-10 Zurich lake', 'day-to-day', 4, '2024-02-10')}
    ${row('2024-03-11', 'day-to-day', 5, '2024-03-11')}
    ${row('No date', 'day-to-day', 2, '')}
    ${more}
  </tbody>
</table>`;

function listPage(html: string = LIST(), url = 'http://localhost/list') {
  const dom = new JSDOM(`<body>${html}</body>`, { url });
  const doc = dom.window.document;
  const input = doc.querySelector<HTMLInputElement>('#folder-filter');
  /** The elements scrolled to, as their text. */
  const scrolled: string[] = [];
  dom.window.Element.prototype.scrollIntoView = function () {
    scrolled.push((this.textContent ?? '').replace(/\s+/g, ' ').trim());
  };
  const setup = () => {
    const table = doc.querySelector('table');
    if (table !== null) enhanceTable(table);
    enhanceFolderList(doc);
  };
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
  /** The names of the rows shown, in the table's order. */
  const shown = () =>
    [...doc.querySelectorAll<HTMLElement>('tbody tr[data-name]')].map(
      (tr) => tr.dataset.name,
    );
  const groups = () =>
    [...doc.querySelectorAll('tr.group-header')].map((tr) =>
      tr.textContent?.trim(),
    );
  const status = () => {
    const el = doc.getElementById('folder-filter-status');
    assert.ok(el);
    return el.hidden
      ? null
      : (el.querySelector('.filter-count')?.textContent ?? '');
  };
  const more = () => {
    const el = doc.querySelector<HTMLElement>('.filter-more');
    assert.ok(el);
    return el.hidden
      ? null
      : (el.querySelector('.filter-more-count')?.textContent ?? '');
  };
  /** What the switch is at. */
  const switchedTo = () =>
    [...doc.querySelectorAll<HTMLElement>('.events-switch button')]
      .filter(
        (b) =>
          b.classList.contains('active') &&
          b.getAttribute('aria-pressed') === 'true',
      )
      .map((b) => b.dataset.show);
  return {
    dom,
    doc,
    input,
    scrolled,
    setup,
    type,
    click,
    shown,
    groups,
    status,
    more,
    switchedTo,
  };
}

const EVENT_ROWS = ['2024-01-05 Zürich', '2024-02-03 Gala 40'];
const ALL_ROWS = [
  '2024-01-05 Zürich',
  '2024-01-20',
  '2024-02-03 Gala 40',
  '2024-02-10 Zurich lake',
  '2024-03-11',
  'No date',
];

describe('enhanceFolderList', () => {
  it('lists the events alone when the switch is at them', () => {
    const p = listPage();
    p.setup();
    assert.deepEqual(p.shown(), EVENT_ROWS);
    assert.deepEqual(p.groups(), ['Jan 2024 (1)', 'Feb 2024 (1)']);
    assert.deepEqual(p.switchedTo(), ['events']);
    assert.equal(p.status(), null);
  });

  it('lists all the folders when the switch is at all', () => {
    const p = listPage(LIST('all'));
    p.setup();
    assert.deepEqual(p.shown(), ALL_ROWS);
    assert.deepEqual(p.switchedTo(), ['all']);
  });

  it('lists all the folders without a switch', () => {
    const p = listPage(LIST(null));
    p.setup();
    assert.deepEqual(p.shown(), ALL_ROWS);
  });

  it('switches between the events and all the folders', () => {
    const p = listPage();
    p.setup();
    p.click('[data-show=all]');
    assert.deepEqual(p.shown(), ALL_ROWS);
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.equal(p.groups()[0], 'Jan 2024 (2)');
    p.click('[data-show=events]');
    assert.deepEqual(p.shown(), EVENT_ROWS);
    assert.deepEqual(p.switchedTo(), ['events']);
  });

  it('filters the folders listed by name', () => {
    const p = listPage(LIST('all'));
    p.setup();
    p.type('zurich');
    assert.deepEqual(p.shown(), [
      '2024-01-05 Zürich',
      '2024-02-10 Zurich lake',
    ]);
    assert.equal(p.status(), '2 of 6 folders · 64 pictures');
    assert.equal(p.more(), null);
    p.type('');
    assert.deepEqual(p.shown(), ALL_ROWS);
    assert.equal(p.status(), null);
  });

  it('says how many more folders match among those not listed', () => {
    const p = listPage();
    p.setup();
    p.type('zurich');
    assert.deepEqual(p.shown(), ['2024-01-05 Zürich']);
    assert.equal(p.status(), '1 of 2 events · 60 pictures');
    assert.equal(p.more(), '1 folder more among the day-to-day ones');
    // Showing them keeps the name.
    p.click('.filter-all');
    assert.deepEqual(p.shown(), [
      '2024-01-05 Zürich',
      '2024-02-10 Zurich lake',
    ]);
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.equal(p.status(), '2 of 6 folders · 64 pictures');
    assert.equal(p.more(), null);
  });

  it('says so when no event matches, but other folders do', () => {
    const p = listPage();
    p.setup();
    p.type('2024-03');
    assert.deepEqual(p.shown(), []);
    assert.equal(p.status(), 'No match among 2 events');
    assert.equal(p.more(), '1 folder more among the day-to-day ones');
  });

  it('clears the name, keeping the switch', () => {
    const p = listPage();
    p.setup();
    p.type('zurich');
    p.click('.filter-clear');
    assert.equal(p.input?.value, '');
    assert.deepEqual(p.shown(), EVENT_ROWS);
    assert.deepEqual(p.switchedTo(), ['events']);
  });

  it('works with the sorting of the table', () => {
    const p = listPage(LIST('all'));
    p.setup();
    p.type('2024');
    p.doc.querySelector<HTMLElement>('th:nth-child(3) button')?.click();
    assert.deepEqual(p.shown(), [
      '2024-01-20',
      '2024-02-10 Zurich lake',
      '2024-03-11',
      '2024-01-05 Zürich',
      '2024-02-03 Gala 40',
    ]);
  });

  it('jumps to the header of a group of the folders', () => {
    const p = listPage();
    p.setup();
    p.click('.jump-menu a[href="#m2024-02"]');
    assert.deepEqual(p.scrolled, ['Feb 2024 (1)']);
    assert.deepEqual(p.switchedTo(), ['events']);
  });

  it('lists all the folders to jump to a group without events', () => {
    const p = listPage();
    p.setup();
    p.click('.jump-menu a[href="#m2024-03"]');
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.deepEqual(p.shown(), ALL_ROWS);
    assert.deepEqual(p.scrolled, ['Mar 2024 (1)']);
  });

  it('lists all the folders to jump to a group whose events lack the name', () => {
    const p = listPage();
    p.setup();
    // February: its event doesn't have the name, a day-to-day folder
    // does, so the group can be jumped to.
    p.type('zurich');
    assert.deepEqual(p.shown(), ['2024-01-05 Zürich']);
    p.click('.jump-menu a[href="#m2024-02"]');
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.deepEqual(p.shown(), [
      '2024-01-05 Zürich',
      '2024-02-10 Zurich lake',
    ]);
    assert.deepEqual(p.scrolled, ['Feb 2024 (1)']);
  });

  it('stays at the events to jump to a group with an event of the name', () => {
    const p = listPage();
    p.setup();
    p.type('zurich');
    p.click('.jump-menu a[href="#m2024-01"]');
    assert.deepEqual(p.switchedTo(), ['events']);
    assert.deepEqual(p.shown(), ['2024-01-05 Zürich']);
    assert.deepEqual(p.scrolled, ['Jan 2024 (1)']);
  });

  it("doesn't follow a jump that is turned off", () => {
    const p = listPage();
    p.setup();
    p.type('zurich');
    const link = p.doc.querySelector<HTMLAnchorElement>(
      '.jump-menu a[href="#m2024-03"]',
    );
    assert.ok(link);
    const click = new p.dom.window.MouseEvent('click', {
      bubbles: true,
      cancelable: true,
    });
    link.dispatchEvent(click);
    assert.equal(click.defaultPrevented, true);
    assert.deepEqual(p.scrolled, []);
    assert.deepEqual(p.switchedTo(), ['events']);
    // And one that is on is followed, for the address to name the group.
    const on = p.doc.querySelector<HTMLAnchorElement>(
      '.jump-menu a[href="#m2024-01"]',
    );
    assert.ok(on);
    const followed = new p.dom.window.MouseEvent('click', {
      bubbles: true,
      cancelable: true,
    });
    on.dispatchEvent(followed);
    assert.equal(followed.defaultPrevented, false);
  });

  it('turns off the jumps to the groups that the name leaves empty', () => {
    const p = listPage();
    p.setup();
    const off = () =>
      [...p.doc.querySelectorAll('.jump-menu a')]
        .filter(
          (a) =>
            a.classList.contains('disabled') &&
            a.getAttribute('aria-disabled') === 'true',
        )
        .map((a) => a.getAttribute('href'));
    assert.deepEqual(off(), []);
    // Found in January and, among the folders not listed, February.
    p.type('zurich');
    assert.deepEqual(off(), ['#m2024-03', '#undated']);
    p.type('');
    assert.deepEqual(off(), []);
    assert.equal(p.doc.querySelector('.jump-menu [aria-disabled]'), null);
  });

  it('counts the rows that the filters of the table leave too', (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = listPage(LIST('all'));
    p.setup();
    p.type('2024');
    assert.equal(p.status(), '5 of 6 folders · 1,272 pictures');
    const pictures = p.doc.querySelector<HTMLInputElement>(
      'tr.filter-row td:nth-child(3) input',
    );
    assert.ok(pictures);
    pictures.value = '<10';
    pictures.dispatchEvent(new p.dom.window.Event('input'));
    t.mock.timers.tick(1000);
    assert.deepEqual(p.shown(), [
      '2024-01-20',
      '2024-02-10 Zurich lake',
      '2024-03-11',
    ]);
    assert.equal(p.status(), '3 of 6 folders · 12 pictures');
  });

  it('jumps to the first row of a group when the rows have no headers', () => {
    const p = listPage(LIST('all'));
    p.setup();
    p.doc.querySelector<HTMLElement>('th:nth-child(3) button')?.click();
    p.click('.jump-menu a[href="#m2024-02"]');
    assert.equal(p.scrolled.length, 1);
    assert.match(p.scrolled[0], /^2024-02-10 Zurich lake/);
  });

  it('follows the address when it changes to another group', () => {
    const p = listPage();
    p.setup();
    p.dom.reconfigure({ url: 'http://localhost/list#m2024-02' });
    p.dom.window.dispatchEvent(new p.dom.window.Event('hashchange'));
    assert.deepEqual(p.scrolled, ['Feb 2024 (1)']);
    // A month with events and other folders stays at its events:
    // only arriving at the page with it lists them all.
    assert.deepEqual(p.switchedTo(), ['events']);
    p.dom.reconfigure({ url: 'http://localhost/list#m2024-03' });
    p.dom.window.dispatchEvent(new p.dom.window.Event('hashchange'));
    assert.deepEqual(p.scrolled, ['Feb 2024 (1)', 'Mar 2024 (1)']);
    assert.deepEqual(p.switchedTo(), ['all']);
  });

  it('shows all the folders of a month named by the address', () => {
    const p = listPage(LIST(), 'http://localhost/list#m2024-01');
    p.setup();
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.deepEqual(p.shown(), ALL_ROWS);
    assert.deepEqual(p.scrolled, ['Jan 2024 (2)']);
  });

  it('keeps to the events for a year named by the address', () => {
    const p = listPage(LIST(), 'http://localhost/list#y2024');
    p.setup();
    assert.deepEqual(p.switchedTo(), ['events']);
    assert.deepEqual(p.scrolled, ['Jan 2024 (1)']);
  });

  it('shows all the folders for a group without events', () => {
    const p = listPage(LIST(), 'http://localhost/list#undated');
    p.setup();
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.equal(p.scrolled.length, 1);
    assert.match(p.scrolled[0], /\(1\)$/);
  });

  it('shows all the folders without a date named by the address', () => {
    const p = listPage(
      LIST('events', row('Old scans', 'occasion', 80, '')),
      'http://localhost/list#undated',
    );
    p.setup();
    assert.deepEqual(p.switchedTo(), ['all']);
    assert.deepEqual(p.shown(), [...ALL_ROWS, 'Old scans']);
  });

  it('ignores an address naming no group of the page', () => {
    for (const fragment of ['#m2030-01', '#y2030', '#else']) {
      const p = listPage(LIST(), `http://localhost/list${fragment}`);
      p.setup();
      assert.deepEqual(p.switchedTo(), ['events'], fragment);
      assert.deepEqual(p.scrolled, [], fragment);
    }
  });

  it('applies a name that the browser fills in on the way back', () => {
    const p = listPage(LIST('all'));
    p.setup();
    assert.ok(p.input);
    p.input.value = 'gala';
    p.dom.window.dispatchEvent(new p.dom.window.Event('pageshow'));
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
  });

  it('does nothing on a page without the list', () => {
    const p = listPage('<input id="folder-filter" type="search"><p>text</p>');
    p.setup();
    p.type('b');
    assert.equal(p.doc.querySelector('[data-excluded]'), null);
  });
});

describe('setupFolderFilters', () => {
  it('sets up the covers at once when the page is ready', () => {
    const p = page();
    setupFolderFilters(p.doc);
    p.type('gala');
    assert.deepEqual(p.shown(), ['2024-02-03 Gala 40']);
  });

  it('sets up the list too', () => {
    const p = listPage();
    setupFolderFilters(p.doc);
    // The table itself is set up by its own script.
    assert.equal(p.doc.querySelectorAll('tr[data-excluded]').length, 4);
  });
});
