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

/*
 * The filters of the folders list, in the page (the server has sent
 * all the folders of the search).
 *
 * The covers view has a box for the names and a button per kind of
 * folder. Without a filter, it shows the folders as rendered, grouped
 * by year and month, with the folded ones hidden behind their month's
 * item. With one, it shows the matching folders, folded or not, as one
 * set of covers (the "flat" class of the covers' container, see the
 * style sheet).
 *
 * The list view has the same box and a switch between the events and
 * all the folders. Its rows are those of a sortable table, which
 * leaves out the rows excluded here, and tells when it has shown its
 * rows (see tablesort.ts).
 */

import {
  DAY_TO_DAY,
  EVENTS,
  FOLDERS,
  counted,
  describeMatches,
  filterWords,
  groupOfFragment,
  isFiltering,
  matchesFolder,
  normalise,
  type FolderFilter,
} from './folders-logic.ts';
import { whenReady } from './ready.ts';
import {
  EXCLUDED_ATTRIBUTE,
  REFRESH_EVENT,
  RENDERED_EVENT,
} from './tablesort.ts';

/**
 * Says so, for whoever changes the pages, when a part that the server
 * always renders is not there: the script then does less than the page
 * promises.
 */
function expectParts(
  page: string,
  parts: Record<string, Element | null | undefined>,
): void {
  const missing = Object.keys(parts).filter((name) => !parts[name]);
  if (missing.length > 0) {
    console.error(`The ${page} lacks: ${missing.join(', ')}`);
  }
}

interface Tile {
  el: HTMLElement;
  /** The folder's name, normalised. */
  name: string;
  kind: string;
  pictures: number;
  /** Whether the page hides the folder when it is not filtered. */
  folded: boolean;
}

/** Sets up the filters of a covers view, if the page has one. */
export function enhanceFolderCovers(doc: Document): void {
  const covers = doc.getElementById('folder-covers');
  if (covers === null) return;
  const input = doc.querySelector<HTMLInputElement>('#folder-filter');
  const chips = [
    ...doc.querySelectorAll<HTMLButtonElement>('.kind-chips button[data-kind]'),
  ];
  const status = doc.getElementById('folder-filter-status');
  const statusText = status?.querySelector('.filter-count') ?? null;
  const jump = doc.querySelector<HTMLButtonElement>('.jump-toggle');
  expectParts('covers view of the folders', {
    'the name box': input,
    'the status of the filters': statusText,
  });

  const tiles: Tile[] = [
    ...covers.querySelectorAll<HTMLElement>('.folder-tile[data-name]'),
  ].map((el) => ({
    el,
    name: normalise(el.dataset.name ?? ''),
    kind: el.dataset.kind ?? '',
    pictures: Number(el.dataset.pics ?? 0) || 0,
    folded: el.classList.contains('folded'),
  }));

  const pressed = (chip: HTMLButtonElement) =>
    chip.getAttribute('aria-pressed') === 'true';

  const currentFilter = (): FolderFilter => ({
    words: filterWords(input?.value ?? ''),
    kinds: new Set(chips.filter(pressed).map((c) => c.dataset.kind ?? '')),
  });

  const apply = (): void => {
    const filter = currentFilter();
    const filtering = isFiltering(filter);
    let shown = 0;
    let pictures = 0;
    for (const tile of tiles) {
      const show = filtering
        ? matchesFolder(filter, tile.name, tile.kind)
        : !tile.folded;
      tile.el.hidden = !show;
      if (show) {
        shown += 1;
        pictures += tile.pictures;
      }
    }
    covers.classList.toggle('flat', filtering);
    // The groups to jump to are not shown while filtering.
    if (jump !== null) jump.disabled = filtering;
    if (status !== null) status.hidden = !filtering;
    if (statusText !== null) {
      statusText.textContent = filtering
        ? describeMatches(shown, tiles.length, pictures)
        : '';
    }
  };

  input?.addEventListener('input', apply);
  for (const chip of chips) {
    chip.addEventListener('click', () => {
      chip.setAttribute('aria-pressed', pressed(chip) ? 'false' : 'true');
      apply();
    });
  }
  status?.querySelector('.filter-clear')?.addEventListener('click', () => {
    if (input !== null) input.value = '';
    for (const chip of chips) chip.setAttribute('aria-pressed', 'false');
    apply();
    input?.focus();
  });
  // A browser going back to the page can fill the box again, with
  // what it held, without an input event.
  doc.defaultView?.addEventListener('pageshow', apply);
  apply();
}

interface ListRow {
  tr: HTMLTableRowElement;
  /** The folder's name, normalised. */
  name: string;
  kind: string;
  pictures: number;
  /** The year and month of the folder ("2024-03"), empty if not known. */
  month: string;
}

const NO_KINDS: ReadonlySet<string> = new Set();

/** Sets up the filters of a list view, if the page has one. */
export function enhanceFolderList(doc: Document): void {
  const table = doc.querySelector<HTMLTableElement>('table#folderlist');
  const body = table?.tBodies[0];
  const view = doc.defaultView;
  if (table === null || body === undefined || view === null) return;
  const input = doc.querySelector<HTMLInputElement>('#folder-filter');
  const status = doc.getElementById('folder-filter-status');
  const statusText = status?.querySelector('.filter-count') ?? null;
  const more = status?.querySelector<HTMLElement>('.filter-more') ?? null;
  const moreText = more?.querySelector('.filter-more-count') ?? null;
  const switches = [
    ...doc.querySelectorAll<HTMLButtonElement>(
      '.events-switch button[data-show]',
    ),
  ];

  const rows: ListRow[] = [...body.rows]
    .filter((tr) => tr.dataset.name !== undefined)
    .map((tr) => ({
      tr,
      name: normalise(tr.dataset.name ?? ''),
      kind: tr.dataset.kind ?? '',
      pictures: Number(tr.dataset.pics ?? 0) || 0,
      month: tr.dataset.month ?? '',
    }));

  const jumps = [...doc.querySelectorAll<HTMLAnchorElement>('.jump-menu a')];
  expectParts('list view of the folders', {
    'the name box': input,
    'the status of the filters': statusText,
  });

  // Whether the list is of the events only: as the server rendered the
  // switch, if there is one.
  let eventsOnly = switches.some(
    (b) => b.dataset.show === 'events' && b.classList.contains('active'),
  );
  let filter: FolderFilter = { words: [], kinds: NO_KINDS };

  /** Whether the switch lists the row's folder. */
  const listed = (row: ListRow) => !eventsOnly || row.kind !== DAY_TO_DAY;
  const matching = (row: ListRow) => matchesFolder(filter, row.name, row.kind);

  const apply = (): void => {
    filter = { words: filterWords(input?.value ?? ''), kinds: NO_KINDS };
    for (const row of rows) {
      row.tr.toggleAttribute(
        EXCLUDED_ATTRIBUTE,
        !(listed(row) && matching(row)),
      );
    }
    for (const button of switches) {
      const on = (button.dataset.show === 'events') === eventsOnly;
      button.classList.toggle('active', on);
      button.setAttribute('aria-pressed', on ? 'true' : 'false');
    }
    // A group none of whose folders has the name can't be jumped to.
    for (const link of jumps) {
      const group = groupOfFragment(link.hash);
      const empty =
        group !== null &&
        !rows.some((row) => group(row.month) && matching(row));
      link.classList.toggle('disabled', empty);
      if (empty) link.setAttribute('aria-disabled', 'true');
      else link.removeAttribute('aria-disabled');
    }
    // The table shows its rows again, and then says so (see below).
    table.dispatchEvent(new view.Event(REFRESH_EVENT));
  };

  // What the name found, counted on the rows that the table shows: its
  // own filters leave rows out too, and change without this script.
  table.addEventListener(RENDERED_EVENT, () => {
    const filtering = isFiltering(filter);
    const shown = rows.filter((row) => row.tr.parentNode === body);
    const pictures = shown.reduce((sum, row) => sum + row.pictures, 0);
    const total = rows.filter(listed).length;
    // The folders with the name that the switch leaves out.
    const left = rows.filter((row) => !listed(row) && matching(row)).length;
    if (status !== null) status.hidden = !filtering;
    if (statusText !== null) {
      statusText.textContent = filtering
        ? describeMatches(
            shown.length,
            total,
            pictures,
            eventsOnly ? EVENTS : FOLDERS,
          )
        : '';
    }
    if (more !== null) more.hidden = !(filtering && left > 0);
    if (moreText !== null) {
      moreText.textContent = `${counted(left, FOLDERS)} more among the day-to-day ones`;
    }
  });

  /**
   * Shows the group of folders that the fragment names: scrolls to its
   * first row, or to the header above it. Only its folders with the
   * name typed count, as the others are not shown. A group that has
   * none of the events listed among them is one of day-to-day folders,
   * so all the folders are listed for it; and so they are for a month,
   * or the folders without a date, when arriving at the page: the
   * covers view's item for their folded folders leads here.
   */
  const open = (fragment: string, arriving: boolean): void => {
    const group = groupOfFragment(fragment);
    if (group === null) return;
    const ofGroup = rows.filter((row) => group(row.month) && matching(row));
    if (ofGroup.length === 0) return;
    const folded = arriving && !fragment.startsWith('#y');
    if (
      eventsOnly &&
      (!ofGroup.some(listed) ||
        (folded && ofGroup.some((row) => row.kind === DAY_TO_DAY)))
    ) {
      eventsOnly = false;
      apply();
    }
    const first = [...body.rows].find(
      (tr) => tr.dataset.month !== undefined && group(tr.dataset.month),
    );
    if (first === undefined) return;
    const above = first.previousElementSibling;
    const target = above?.classList.contains('group-header') ? above : first;
    target.scrollIntoView({ block: 'start' });
  };

  input?.addEventListener('input', apply);
  for (const button of switches) {
    button.addEventListener('click', () => {
      eventsOnly = button.dataset.show === 'events';
      apply();
    });
  }
  status?.querySelector('.filter-clear')?.addEventListener('click', () => {
    if (input !== null) input.value = '';
    apply();
    input?.focus();
  });
  status?.querySelector('.filter-all')?.addEventListener('click', () => {
    eventsOnly = false;
    apply();
  });
  // The menu's items name their groups in the address, which changes
  // on the first use of an item; the item itself covers the later
  // ones, and the address going back and forth.
  for (const link of jumps) {
    link.addEventListener('click', (event) => {
      // An item that is turned off can still be reached by the
      // keyboard: it then leaves the address as it is.
      if (link.classList.contains('disabled')) event.preventDefault();
      else open(link.hash, false);
    });
  }
  view.addEventListener('hashchange', () => open(view.location.hash, false));
  view.addEventListener('pageshow', apply);
  apply();
  open(view.location.hash, true);
}

/** Sets up the filters of the folders list, once the page is ready. */
export function setupFolderFilters(doc: Document = document): void {
  whenReady(() => {
    enhanceFolderCovers(doc);
    enhanceFolderList(doc);
  }, doc);
}
