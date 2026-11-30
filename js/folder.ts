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

// The script of a folder's page (see Handler/Folder.hs): it corrects
// the shapes of the grid's pictures, and makes the menu of the
// sub-folders work in the list. The rest of the page works without it.

import { fixAspectRatio } from './grid.ts';
import { whenReady } from './ready.ts';

/**
 * The grid view: gives each picture's item the picture's own aspect
 * ratio, where the server didn't know it or the picture shown differs
 * (see fixAspectRatio); for the pictures already loaded, and for the
 * others as they load (load events don't bubble, hence the capture).
 */
export function enhanceFolderGrid(doc: Document): void {
  const grid = doc.getElementById('folder-grid');
  if (grid === null) return;
  for (const img of grid.querySelectorAll('img')) {
    if (img.complete) fixAspectRatio(img);
  }
  grid.addEventListener(
    'load',
    (event) => {
      const target = event.target as Element | null;
      if (target?.tagName === 'IMG') fixAspectRatio(target as HTMLImageElement);
    },
    true,
  );
}

/** The fragments naming the sub-folders, as the page's menu has them. */
const SUB_FOLDER = /^#(sub-\d+)$/;

/**
 * The list view: the menu's items name the sub-folders in the address,
 * as in the grid view, but the list has no element per sub-folder: its
 * rows belong to the table's script, which orders and groups them. So
 * an item scrolls to the first row of its sub-folder, as the table
 * shows them now, or to the group's header when one is right above
 * that row (as when the table is grouped by sub-folder). A sub-folder
 * none of whose rows is shown (the table's filters leave rows out) is
 * not scrolled to.
 */
export function enhanceFolderPictureList(doc: Document): void {
  const table = doc.querySelector<HTMLTableElement>('table#imagelist');
  const body = table?.tBodies[0];
  const view = doc.defaultView;
  const jumps = [...doc.querySelectorAll<HTMLAnchorElement>('.jump-menu a')];
  if (body === undefined || view === null || jumps.length === 0) return;

  const open = (fragment: string): void => {
    const sub = SUB_FOLDER.exec(fragment)?.[1];
    if (sub === undefined) return;
    const first = [...body.rows].find((tr) => tr.dataset.sub === sub);
    if (first === undefined) return;
    const above = first.previousElementSibling;
    const target = above?.classList.contains('group-header') ? above : first;
    target.scrollIntoView({ block: 'start' });
  };

  // A click scrolls each time, also when the address doesn't change
  // (the same item again); the change of the address covers arriving
  // with one and going back and forth.
  for (const link of jumps) {
    link.addEventListener('click', () => open(link.hash));
  }
  view.addEventListener('hashchange', () => open(view.location.hash));
  open(view.location.hash);
}

/** Sets up the views of a folder's page, if the page is one. */
export function setupFolderPage(doc: Document = document): void {
  whenReady(() => {
    enhanceFolderGrid(doc);
    enhanceFolderPictureList(doc);
  }, doc);
}
