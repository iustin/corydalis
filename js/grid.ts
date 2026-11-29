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

// The image grid of the browse page: rows of pictures laid out by the
// style sheet (see the .grid rules in css/basic.css). The script only
// corrects wrong aspect ratios, and loads further pages. The library
// (Infinite Scroll) is passed in by js/imagegrid.ts, so that the tests
// can run this without a browser.

import type InfiniteScroll from 'infinite-scroll';

/** The library used by the grid. */
export type GridLibs = {
  /** Creates the infinite scrolling. */
  infiniteScroll: (
    element: Element,
    options: InfiniteScroll.Options,
  ) => Pick<InfiniteScroll, 'on' | 'pageIndex' | 'loadNextPage'>;
};

/** The grid settings, from the boot element. */
export type GridSettings = {
  /** The URL of the first page. */
  pathUrl: string;
  /** The index of the current page. */
  pageIndex: number;
  /** The number of images on the page. */
  initialCount: number;
  debug: boolean;
};

/** Reads the grid settings from the boot element's data attributes. */
export function gridSettings(boot: HTMLElement): GridSettings {
  return {
    pathUrl: boot.dataset.pathUrl || '',
    pageIndex: parseInt(boot.dataset.pageIndex || '0', 10),
    initialCount: parseInt(boot.dataset.initialCount || '0', 10),
    debug: boot.dataset.debug === 'true',
  };
}

/**
 * Returns the path template of the pages, for Infinite Scroll: the URL of
 * the first page, with `{{#}}` for the page number.
 */
export function pagePathTemplate(pathUrl: string): string {
  return pathUrl.replace('/0?', '/{{#}}?');
}

/** The link to the next page, in a page that has one. */
const NEXT_PAGE = '.pagination-next';

/**
 * How much of the grid is kept loaded below the window, in window
 * heights: further pages are asked for when less is left.
 */
const LOAD_AHEAD = 2;

/**
 * How far the aspect ratio of a loaded picture can be from the one its
 * item declares (as a fraction of the picture's own) before the item is
 * corrected: the picture loaded is a preview, its size rounded to whole
 * pixels, so its aspect ratio differs slightly from the declared one.
 */
const ASPECT_RATIO_TOLERANCE = 0.02;

/**
 * Sets the aspect ratio of the grid item of a loaded picture to the
 * picture's own, if the item declares none or another one. The server
 * declares it from the picture's metadata (as the `--ar` custom property,
 * from which the style sheet sizes the item), so that the rows are laid
 * out before the pictures load; but it can be unknown or differ from what
 * is shown (e.g. the preview embedded in a raw file, or an error image).
 */
export function fixAspectRatio(img: HTMLImageElement): void {
  const item = img.closest<HTMLElement>('.grid-item');
  if (!item || !img.naturalWidth || !img.naturalHeight) return;
  const actual = img.naturalWidth / img.naturalHeight;
  const declared = parseFloat(item.style.getPropertyValue('--ar'));
  if (Math.abs(declared - actual) <= actual * ASPECT_RATIO_TOLERANCE) return;
  item.style.setProperty('--ar', actual.toFixed(4));
}

/**
 * Sets up the image grid of the page, if it has one, updating the image
 * count (in the `howmany` element) as further pages are loaded.
 */
export function setupImageGrid(libs: GridLibs, doc: Document = document): void {
  const bootdiv = doc.getElementById('boot');
  if (!bootdiv) return;
  const settings = gridSettings(bootdiv);
  let count = settings.initialCount;
  const howmany = doc.getElementById('howmany');
  const gridElement = doc.querySelector('.grid');
  if (!gridElement) return;

  // Correct the aspect ratios of the pictures already loaded, before the
  // grid is measured, and of the others as they load, including those of
  // further pages (load events don't bubble, hence the capture).
  for (const img of gridElement.querySelectorAll('img')) {
    if (img.complete) fixAspectRatio(img);
  }
  // Set below, once there are further pages to load.
  let loadAhead = () => {};
  gridElement.addEventListener(
    'load',
    (event) => {
      const target = event.target as Element | null;
      if (target?.tagName !== 'IMG') return;
      fixAspectRatio(target as HTMLImageElement);
      loadAhead();
    },
    true,
  );

  // The page shown is the last one: nothing more to load. The library
  // can't tell: it looks for the link to the next page (checkLastPage)
  // only in the pages it loads, so it would ask for one more page, as
  // soon as the end of the grid is near (see loadAhead; right away for a
  // short grid). Without the library, the page's own "no more images"
  // stays (see hideNav).
  if (!doc.querySelector(NEXT_PAGE)) return;

  const infScroll = libs.infiniteScroll(gridElement, {
    path: pagePathTemplate(settings.pathUrl),
    append: '.grid-item',
    history: 'replace',
    checkLastPage: NEXT_PAGE,
    // The script says when to load a page (see loadAhead).
    loadOnScroll: false,
    hideNav: '.pagination',
    // Shows the loading, last page and error messages from the template.
    status: '.page-load-status',
    debug: settings.debug,
  });
  // The page being shown: the library only finds it in the address if
  // that looks exactly like the path above, which a hand-written query
  // might not.
  infScroll.pageIndex = settings.pageIndex;

  // Loads another page when less than LOAD_AHEAD window heights of the
  // grid are left below the window, so that the page is there before
  // the scrolling reaches the end of the grid, even if loading it takes
  // a while (the request can wait behind those for the pictures). This
  // is cheap: the rows have their height before the pictures load, so
  // this doesn't load more pages than it takes to have that much below
  // the window, and the pictures are only loaded when they come near
  // the window.
  //
  // Checked on scrolling, but also at the start, when a page is added
  // (a page can be shorter than that: a tall window, or few pictures
  // per page), when a picture loads (the grid changes height if it has
  // other proportions than declared) and when the window changes size.
  // Does nothing while a page is loading, after the last one, or after
  // a failed load.
  //
  // The library can load on scrolling itself, but only at a distance in
  // pixels from the end of the grid (its scrollThreshold, 400 by
  // default, less than a window), and its option for filling the window
  // at the start (prefill) doesn't show the loading message: it starts
  // loading before the part showing the messages is set up, and hides
  // the message again as each page is added.
  const view = doc.defaultView;
  loadAhead = () => {
    if (!view) return;
    const below = gridElement.getBoundingClientRect().bottom - view.innerHeight;
    if (below < LOAD_AHEAD * view.innerHeight) void infScroll.loadNextPage();
  };
  view?.addEventListener('resize', loadAhead);
  view?.addEventListener('scroll', loadAhead, { passive: true });

  // Failed page loads are reported via this event (the library catches
  // the errors itself, so the loading promises never reject).
  infScroll.on('error', (error, path) => {
    console.error('Failed to load more images from', path, error);
  });
  infScroll.on('append', (response, path, items) => {
    count = count + items.length;
    if (howmany) {
      howmany.textContent = count.toString();
    }
    console.log('now viewing', count);
    loadAhead();
  });
  // Now that the handlers above are in place.
  loadAhead();
}
