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
// corrects wrong aspect ratios, loads further pages, and keeps the
// address at the page being looked at. The library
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
  /**
   * The URL of the first page alone, for the script: an address of its
   * own, which a browser never loads as a document, so that it can't
   * answer the script's request with a document it kept (with all the
   * pages up to that one).
   */
  onePageUrl: string;
  /**
   * The index of the page in the address: the last page the document
   * has (unless it is past the last page of the search).
   */
  pageIndex: number;
  /** The index of the first page the document has. */
  firstPage: number;
  /** The number of images in the document. */
  initialCount: number;
  /** The number of images of a page (0 if unknown). */
  pageSize: number;
  debug: boolean;
};

/** Reads the grid settings from the boot element's data attributes. */
export function gridSettings(boot: HTMLElement): GridSettings {
  return {
    pathUrl: boot.dataset.pathUrl || '',
    onePageUrl: boot.dataset.onePageUrl || '',
    pageIndex: parseInt(boot.dataset.pageIndex || '0', 10),
    firstPage: parseInt(boot.dataset.firstPage || '0', 10),
    initialCount: parseInt(boot.dataset.initialCount || '0', 10),
    pageSize: parseInt(boot.dataset.pageSize || '0', 10),
    debug: boot.dataset.debug === 'true',
  };
}

/**
 * Returns the path template of the pages: the URL of the first page,
 * with `{{#}}` for the page number.
 */
export function pagePathTemplate(pathUrl: string): string {
  return pathUrl.replace('/0?', '/{{#}}?');
}

/** The address of the grid up to the page with the given index. */
export function pageAddress(pathUrl: string, index: number): string {
  return pagePathTemplate(pathUrl).replace('{{#}}', `${index}`);
}

/**
 * The first item of a page of the grid, and the address of the grid up
 * to that page.
 */
export type PageStart = { item: Element; path: string };

/**
 * Returns the starts of the pages in a grid as the server sends it: the
 * pages from the document's first one (the first page of the search,
 * for a document loaded by a browser) to the one in the address, in
 * order. Without a page size, the grid counts as one page.
 */
export function pageStarts(grid: Element, settings: GridSettings): PageStart[] {
  const pathOf = (index: number) => pageAddress(settings.pathUrl, index);
  const items = grid.querySelectorAll('.grid-item');
  const size = settings.pageSize;
  if (size <= 0) {
    return items.length
      ? [{ item: items[0], path: pathOf(settings.pageIndex) }]
      : [];
  }
  const starts: PageStart[] = [];
  for (let i = 0; i < items.length; i += size) {
    starts.push({
      item: items[i],
      path: pathOf(settings.firstPage + i / size),
    });
  }
  return starts;
}

/**
 * Returns the address of the last page that has (or had) pictures in a
 * window of the given height, if any: the last one that starts above
 * the bottom of the window. The server answers that address with all
 * the pages up to that one, so everything in the window, and above it.
 */
export function pageInView(
  starts: PageStart[],
  windowHeight: number,
): string | undefined {
  let path: string | undefined;
  for (const start of starts) {
    if (start.item.getBoundingClientRect().top >= windowHeight) break;
    path = start.path;
  }
  return path;
}

/**
 * How long after the scrolling starts the address is updated, and how
 * long at least between two updates while it goes on, in milliseconds:
 * browsers limit how often a page changes its address.
 */
const ADDRESS_DELAY = 150;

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

  // Keeps the address at the last page in view, replacing the entry in
  // the history: reloading the page, or coming back to it, then shows
  // the grid up to that page, which the browser can scroll to where it
  // was, as the rows have their place before the pictures load. The
  // address is set without its origin, so always within this site.
  //
  // (The library can follow the pages itself, its history option, but
  // it takes the document it started with as one page, and expects a
  // server that answers an address with that page alone: it scrolls
  // the window before leaving the page, to where that page would be.)
  const view = doc.defaultView;
  const starts = pageStarts(gridElement, settings);
  // Set below, if the page has a window.
  let followAddress = () => {};
  if (view) {
    let addressTimer: number | undefined;
    const updateAddress = () => {
      addressTimer = undefined;
      const path = pageInView(starts, view.innerHeight);
      if (path === undefined) return;
      const { pathname, search } = new URL(path, view.location.href);
      const address = pathname + search;
      if (address === view.location.pathname + view.location.search) return;
      view.history.replaceState(view.history.state, '', address);
    };
    // A while after the scrolling starts, and then at most that often
    // while it goes on (so also when it never pauses, as when dragging
    // the scroll bar): a timer that is waiting sees where the scrolling
    // got to, and the scrolling after it starts another. Also started
    // when a page is added in the window (see the pages added below).
    followAddress = () => {
      addressTimer ??= view.setTimeout(updateAddress, ADDRESS_DELAY);
    };
    view.addEventListener('scroll', followAddress, { passive: true });
    // A click can leave the page (a picture, or any other link) before
    // that timer: e.g. a tap while the scrolling still slows down. The
    // address is then set right away, for coming back to this place.
    doc.addEventListener(
      'click',
      () => {
        if (addressTimer === undefined) return;
        view.clearTimeout(addressTimer);
        updateAddress();
      },
      true,
    );
  }

  // The page shown is the last one: nothing more to load. The library
  // can't tell: it looks for the link to the next page (checkLastPage)
  // only in the pages it loads, so it would ask for one more page, as
  // soon as the end of the grid is near (see loadAhead; right away for a
  // short grid). Without the library, the page's own "no more images"
  // stays (see hideNav).
  if (!doc.querySelector(NEXT_PAGE)) return;

  const infScroll = libs.infiniteScroll(gridElement, {
    // The pages alone: the address in pathUrl has all the pages up to
    // the one asked for.
    path: pagePathTemplate(settings.onePageUrl),
    append: '.grid-item',
    fetchOptions: {
      // A redirect counts as a failed request. Followed, it would lead
      // to a page without images, which would count as the last page:
      // the grid would say "no more images". The server answers a
      // request for a page with 401 once the session has ended (see
      // `isPagePart` in `src/Foundation.hs`), so this is a second guard.
      redirect: 'error',
    },
    // The script keeps the address itself (see above).
    history: false,
    checkLastPage: NEXT_PAGE,
    // The script says when to load a page (see loadAhead).
    loadOnScroll: false,
    hideNav: '.pagination',
    // Shows the loading, last page and error messages from the template.
    status: '.page-load-status',
    debug: settings.debug,
  });
  // The last page of the document: the library only finds it in the
  // address if that looks exactly like the path above, which a
  // hand-written query might not.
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
  loadAhead = () => {
    if (!view) return;
    const below = gridElement.getBoundingClientRect().bottom - view.innerHeight;
    if (below < LOAD_AHEAD * view.innerHeight) void infScroll.loadNextPage();
  };
  view?.addEventListener('resize', loadAhead);
  view?.addEventListener('scroll', loadAhead, { passive: true });

  // Failed page loads are reported via this event (the library catches
  // the errors itself, so the loading promises never reject). There is
  // a response only if the server answered, with an error.
  infScroll.on('error', (error, path, response?: Response) => {
    const status = response ? `(status ${response.status})` : '';
    console.error('Failed to load more images from', path, status, error);
  });
  infScroll.on('append', (response, path, items) => {
    count = count + items.length;
    if (howmany) {
      howmany.textContent = count.toString();
    }
    console.log('now viewing', count);
    // The grid's address up to that page, not the one the page came
    // from (see onePageUrl); the library has counted the page by now.
    if (items[0]) {
      const item = items[0] as Element;
      starts.push({
        item,
        path: pageAddress(settings.pathUrl, infScroll.pageIndex),
      });
      // A page added in the window (the scrolling got to the end of the
      // grid before it, or the window is taller than the grid) is now
      // the last one in view, without any scrolling for the address to
      // follow. One added below the window changes nothing: on a reload,
      // the browser may not have scrolled the window back to where it
      // was yet, which would take the address back to the first page.
      if (view && item.getBoundingClientRect().top < view.innerHeight) {
        followAddress();
      }
    }
    loadAhead();
  });
  // Now that the handlers above are in place.
  loadAhead();
}
