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
 * The filters of the folders list's covers view: a box for the names
 * and a button per kind of folder. Without a filter, the page shows
 * the folders as rendered, grouped by year and month, with the folded
 * ones hidden behind their month's item. With one, it shows the
 * matching folders, folded or not, as one set of covers (the "flat"
 * class of the covers' container, see the style sheet).
 */

import {
  describeMatches,
  filterWords,
  isFiltering,
  matchesFolder,
  normalise,
  type FolderFilter,
} from './folders-logic.ts';
import { whenReady } from './ready.ts';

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

/** Sets up the filters of the folders list, once the page is ready. */
export function setupFolderFilters(doc: Document = document): void {
  whenReady(() => enhanceFolderCovers(doc), doc);
}
