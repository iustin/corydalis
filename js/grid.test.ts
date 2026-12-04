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
import { afterEach, describe, it } from 'node:test';

import { JSDOM, VirtualConsole } from 'jsdom';
import type InfiniteScroll from 'infinite-scroll';

import {
  type GridLibs,
  fixAspectRatio,
  gridSettings,
  pageInView,
  pagePathTemplate,
  pageStarts,
  setupImageGrid,
} from './grid.ts';

/** The address of the test pages. */
const PAGE_URL = 'http://localhost/browse/3?q=x';

/**
 * A page with a boot element with the given attributes, the body, and
 * the link to the next page, unless it is the last one.
 */
function page(
  bootAttrs: string | null,
  body = '<div class="grid"></div>',
  last = false,
) {
  const boot = bootAttrs === null ? '' : `<div id="boot" ${bootAttrs}></div>`;
  const next = last ? '' : '<a class="pagination-next"></a>';
  const virtualConsole = new VirtualConsole();
  virtualConsole.on('jsdomError', (error) => pageErrors.push(error));
  const dom = new JSDOM(`${boot}${body}${next}`, {
    url: PAGE_URL,
    virtualConsole,
  });
  return dom.window.document;
}

/**
 * The errors of the pages' scripts: an exception in an event listener
 * doesn't reach the test that dispatched the event.
 */
const pageErrors: Error[] = [];
afterEach(() => {
  assert.deepEqual(pageErrors.splice(0), []);
});

type Handler = (...args: never[]) => void;

/** Fake libraries, recording their use. */
function fakeLibs() {
  const calls = {
    scroll: [] as { element: Element; options: InfiniteScroll.Options }[],
    handlers: {} as Record<string, Handler>,
    /**
     * The pages asked for: for each, the index of the page before it,
     * and the events handled by then.
     */
    loads: [] as { after: number; handled: string[] }[],
  };
  const scroll = { pageIndex: 1 } as ReturnType<GridLibs['infiniteScroll']>;
  scroll.on = ((event: string, handler: Handler) => {
    calls.handlers[event] = handler;
  }) as typeof scroll.on;
  scroll.loadNextPage = (() => {
    calls.loads.push({
      after: scroll.pageIndex,
      handled: Object.keys(calls.handlers).sort(),
    });
    return Promise.resolve();
  }) as unknown as typeof scroll.loadNextPage;
  const libs: GridLibs = {
    infiniteScroll: (element, options) => {
      calls.scroll.push({ element, options });
      return scroll;
    },
  };
  return { libs, calls, scroll };
}

/** A grid with one item, declaring the given aspect ratio (if any). */
function gridWithItem(ar: string | null) {
  const style = ar === null ? '' : ` style="--ar: ${ar}"`;
  return `<div class="grid"><a class="grid-item"${style}><img></a></div>`;
}

/** Makes the image look loaded, with the given size. */
function setNaturalSize(img: HTMLImageElement, width: number, height: number) {
  const define = (name: string, value: number | boolean) =>
    Object.defineProperty(img, name, { value, configurable: true });
  define('naturalWidth', width);
  define('naturalHeight', height);
  define('complete', true);
}

/** Makes the image look as if still loading. */
function setLoading(img: HTMLImageElement) {
  Object.defineProperty(img, 'complete', { value: false, configurable: true });
}

/**
 * Puts the end of the page's grid at the given distance from the top of
 * the window (the test window is 768 high, so the grid is kept loaded
 * down to 3 * 768 = 2304; without this, the grid ends at 0, as nothing
 * is laid out).
 */
function setGridBottom(doc: Document, bottom: number) {
  const grid = doc.querySelector('.grid') as Element;
  grid.getBoundingClientRect = () => ({ bottom }) as DOMRect;
}

/** A grid with the given number of items. */
function gridWithItems(count: number) {
  return `<div class="grid">${'<a class="grid-item"></a>'.repeat(count)}</div>`;
}

/** Puts the top of an element at the given distance from the window's. */
function setTop(element: Element, top: number) {
  element.getBoundingClientRect = () => ({ top }) as DOMRect;
}

/**
 * Replaces the timers of the page's window: the functions set are kept
 * until `run` calls them, and their delays recorded.
 */
function fakeTimers(doc: Document) {
  const view = doc.defaultView!;
  const pending = new Map<number, () => void>();
  const delays: number[] = [];
  let last = 0;
  view.setTimeout = ((fn: () => void, delay: number) => {
    pending.set(++last, fn);
    delays.push(delay);
    return last;
  }) as typeof view.setTimeout;
  view.clearTimeout = ((id: number) => {
    pending.delete(id);
  }) as typeof view.clearTimeout;
  return {
    pending,
    delays,
    run: () => {
      const fns = [...pending.values()];
      pending.clear();
      fns.forEach((fn) => fn());
    },
  };
}

/** The image of the page's (only) grid item, and the item's aspect ratio. */
function itemOf(doc: Document) {
  const item = doc.querySelector('.grid-item') as HTMLElement;
  return {
    img: doc.querySelector('.grid-item img') as HTMLImageElement,
    ar: () => item.style.getPropertyValue('--ar'),
  };
}

describe('gridSettings', () => {
  const boot = (attrs: string) =>
    page(attrs).getElementById('boot') as HTMLElement;

  it('reads the boot data', () => {
    assert.deepEqual(
      gridSettings(
        boot(
          'data-path-url="/browse/0?q=x" data-one-page-url="/page/0?q=x" ' +
            'data-page-index="2" data-first-page="1" data-initial-count="30" ' +
            'data-page-size="16" data-debug="true"',
        ),
      ),
      {
        pathUrl: '/browse/0?q=x',
        onePageUrl: '/page/0?q=x',
        pageIndex: 2,
        firstPage: 1,
        initialCount: 30,
        pageSize: 16,
        debug: true,
      },
    );
  });

  it('has defaults', () => {
    assert.deepEqual(gridSettings(boot('')), {
      pathUrl: '',
      onePageUrl: '',
      pageIndex: 0,
      firstPage: 0,
      initialCount: 0,
      pageSize: 0,
      debug: false,
    });
  });
});

describe('pagePathTemplate', () => {
  it('replaces the first page number', () => {
    assert.equal(pagePathTemplate('/browse/0?q=x'), '/browse/{{#}}?q=x');
  });
  it('keeps URLs without one', () => {
    assert.equal(pagePathTemplate('/browse/1?q=x'), '/browse/1?q=x');
    assert.equal(pagePathTemplate(''), '');
  });
});

describe('pageStarts', () => {
  const settings = {
    pathUrl: '/browse/0?q=x',
    onePageUrl: '/page/0?q=x',
    pageIndex: 2,
    firstPage: 0,
    initialCount: 5,
    pageSize: 2,
    debug: false,
  };
  const grid = (count: number) =>
    page(null, gridWithItems(count)).querySelector('.grid') as Element;

  it('finds the first item of each page, with its address', () => {
    const element = grid(5);
    const items = element.querySelectorAll('.grid-item');
    assert.deepEqual(pageStarts(element, settings), [
      { item: items[0], path: '/browse/0?q=x' },
      { item: items[2], path: '/browse/1?q=x' },
      { item: items[4], path: '/browse/2?q=x' },
    ]);
  });

  it('counts the pages from the first one of the document', () => {
    const element = grid(3);
    const items = element.querySelectorAll('.grid-item');
    assert.deepEqual(pageStarts(element, { ...settings, firstPage: 7 }), [
      { item: items[0], path: '/browse/7?q=x' },
      { item: items[2], path: '/browse/8?q=x' },
    ]);
  });

  it('takes the grid as one page without a page size', () => {
    const element = grid(5);
    assert.deepEqual(pageStarts(element, { ...settings, pageSize: 0 }), [
      { item: element.querySelector('.grid-item'), path: '/browse/2?q=x' },
    ]);
  });

  it('finds nothing in an empty grid', () => {
    assert.deepEqual(pageStarts(grid(0), settings), []);
    assert.deepEqual(pageStarts(grid(0), { ...settings, pageSize: 0 }), []);
  });
});

describe('pageInView', () => {
  const starts = (...tops: number[]) => {
    const doc = page(null, gridWithItems(tops.length));
    return [...doc.querySelectorAll('.grid-item')].map((item, i) => {
      setTop(item, tops[i]);
      return { item, path: `/browse/${i}` };
    });
  };

  it('finds the last page that starts above the bottom of the window', () => {
    // Also if it starts above the window.
    assert.equal(pageInView(starts(-900, -100, 2000), 768), '/browse/1');
    assert.equal(pageInView(starts(0, 767, 2000), 768), '/browse/1');
    // The page right below the window isn't in it.
    assert.equal(pageInView(starts(0, 768, 2000), 768), '/browse/0');
    assert.equal(pageInView(starts(-5000, -3000, -900), 768), '/browse/2');
  });

  it('finds nothing if no page has reached the window', () => {
    assert.equal(pageInView(starts(800, 2000), 768), undefined);
    assert.equal(pageInView([], 768), undefined);
  });
});

describe('setupImageGrid', () => {
  const BOOT =
    'data-path-url="/browse/0?q=x" data-one-page-url="/page/0?q=x" ' +
    'data-page-index="3" data-initial-count="10" data-debug="false"';

  it('does nothing without a boot element or grid', () => {
    for (const doc of [page(null), page(BOOT, '')]) {
      const { libs, calls } = fakeLibs();
      setupImageGrid(libs, doc);
      assert.deepEqual(calls.scroll, []);
    }
  });

  it('corrects the aspect ratio of the pictures already loaded', () => {
    const doc = page(BOOT, gridWithItem('1.5000'));
    const { img, ar } = itemOf(doc);
    setNaturalSize(img, 200, 300);
    setupImageGrid(fakeLibs().libs, doc);
    assert.equal(ar(), '0.6667');
  });

  it('leaves the pictures still loading alone', () => {
    const doc = page(BOOT, gridWithItem('1.5000'));
    const { img, ar } = itemOf(doc);
    // Its size can be known before it has loaded: left to its load event.
    setNaturalSize(img, 200, 300);
    setLoading(img);
    setupImageGrid(fakeLibs().libs, doc);
    assert.equal(ar(), '1.5000');
  });

  it('corrects the aspect ratio of the pictures as they load', () => {
    const doc = page(BOOT, gridWithItem(null));
    const { img, ar } = itemOf(doc);
    setLoading(img);
    setupImageGrid(fakeLibs().libs, doc);
    assert.equal(ar(), '');
    setNaturalSize(img, 400, 100);
    const Event = doc.defaultView!.Event;
    img.dispatchEvent(new Event('load'));
    assert.equal(ar(), '4.0000');
  });

  it('corrects the pictures of further pages', () => {
    const doc = page(BOOT);
    setupImageGrid(fakeLibs().libs, doc);
    const grid = doc.querySelector('.grid') as Element;
    grid.innerHTML = '<a class="grid-item"><img></a>';
    const { img, ar } = itemOf(doc);
    setNaturalSize(img, 100, 100);
    img.dispatchEvent(new doc.defaultView!.Event('load'));
    assert.equal(ar(), '1.0000');
  });

  it('ignores load events of other elements', () => {
    const doc = page(
      BOOT,
      '<div class="grid"><a class="grid-item"><span></span></a></div>',
    );
    setupImageGrid(fakeLibs().libs, doc);
    const span = doc.querySelector('span') as HTMLElement;
    // Even one that looks like a loaded picture.
    setNaturalSize(span as unknown as HTMLImageElement, 200, 300);
    span.dispatchEvent(new doc.defaultView!.Event('load'));
    const item = doc.querySelector('.grid-item') as HTMLElement;
    assert.equal(item.style.getPropertyValue('--ar'), '');
  });

  it('loads a page right away if little of the grid is below the window', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 2303);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    // The page after the one shown, once the handlers are in place: the
    // one counting the pictures, and the library's own, which show the
    // loading message, are set up by then.
    assert.deepEqual(calls.loads, [{ after: 3, handled: ['append', 'error'] }]);
  });

  it('loads nothing right away if two window heights are below the window', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 2304);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    assert.deepEqual(calls.loads, []);
  });

  it('loads another page when the scrolling comes near the end', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 5000);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    const scroll = () =>
      doc.defaultView!.dispatchEvent(new doc.defaultView!.Event('scroll'));
    scroll();
    assert.equal(calls.loads.length, 0);
    setGridBottom(doc, 2000);
    scroll();
    assert.equal(calls.loads.length, 1);
  });

  it('loads another page if the loaded pictures make the grid shorter', () => {
    const doc = page(BOOT, gridWithItem('1.5000'));
    setGridBottom(doc, 5000);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    const { img } = itemOf(doc);
    const load = () => img.dispatchEvent(new doc.defaultView!.Event('load'));
    setNaturalSize(img, 200, 300);
    // Long enough, also after the correction: nothing to do.
    load();
    assert.equal(calls.loads.length, 0);
    // The correction made the grid too short.
    setGridBottom(doc, 2000);
    load();
    assert.equal(calls.loads.length, 1);
  });

  it('loads another page if the window grows', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 2400);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    const view = doc.defaultView!;
    const resize = () => view.dispatchEvent(new view.Event('resize'));
    resize();
    assert.equal(calls.loads.length, 0);
    Object.defineProperty(view, 'innerHeight', { value: 900 });
    resize();
    assert.equal(calls.loads.length, 1);
  });

  it('loads another page if an added page is not enough', (t) => {
    t.mock.method(console, 'log', () => {});
    const doc = page(BOOT);
    setGridBottom(doc, 5000);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    const append = calls.handlers.append as (
      response: unknown,
      path: string,
      items: { length: number },
    ) => void;
    // E.g. after the window grew by more than a page.
    setGridBottom(doc, 2000);
    append(null, '/browse/4', { length: 5 });
    assert.equal(calls.loads.length, 1);
    setGridBottom(doc, 5000);
    append(null, '/browse/5', { length: 5 });
    assert.equal(calls.loads.length, 1);
  });

  it('sets up no loading of pages on the last page', () => {
    // A grid that ends in the window.
    const doc = page(BOOT, gridWithItem(null), true);
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    // The library would ask for the next page to find out there is none.
    assert.deepEqual(calls.scroll, []);
    // The pictures are still corrected as they load, and resizing or
    // scrolling the window loads nothing (no error either, see
    // pageErrors).
    const { img, ar } = itemOf(doc);
    setNaturalSize(img, 400, 100);
    const Event = doc.defaultView!.Event;
    img.dispatchEvent(new Event('load'));
    assert.equal(ar(), '4.0000');
    doc.defaultView!.dispatchEvent(new Event('resize'));
    doc.defaultView!.dispatchEvent(new Event('scroll'));
  });

  it('sets up the loading of further pages', () => {
    const doc = page(BOOT);
    const { libs, calls, scroll } = fakeLibs();
    setupImageGrid(libs, doc);
    assert.equal(calls.scroll.length, 1);
    const { element, options } = calls.scroll[0];
    assert.equal(element, doc.querySelector('.grid'));
    // The pages alone, from their own address: the grid's address has
    // all the pages up to the one in it, and a browser could answer a
    // request for it with what it kept for that address.
    assert.equal(options.path, '/page/{{#}}?q=x');
    assert.equal(options.append, '.grid-item');
    // Infinite Scroll gets no layout library to notify.
    assert.equal(options.outlayer, undefined);
    assert.equal(options.debug, false);
    // The script keeps the address itself.
    assert.equal(options.history, false);
    assert.deepEqual(options.fetchOptions, { redirect: 'error' });
    assert.equal(options.checkLastPage, '.pagination-next');
    // The script asks for the pages itself.
    assert.equal(options.loadOnScroll, false);
    assert.equal(options.hideNav, '.pagination');
    assert.equal(options.status, '.page-load-status');
    assert.equal(scroll.pageIndex, 3);
  });

  describe('the address', () => {
    // Pages of two items; the address of the test pages is page 3's.
    const PAGED =
      'data-path-url="/browse/0?q=x" data-one-page-url="/page/0?q=x" ' +
      'data-page-index="3" data-initial-count="8" data-page-size="2"';
    /**
     * Sets up the grid, with a page for each of the given tops, starting
     * there.
     */
    const setup = (tops: number[], last = false, boot = PAGED) => {
      const doc = page(boot, gridWithItems(2 * tops.length), last);
      const items = doc.querySelectorAll('.grid-item');
      tops.forEach((top, i) => setTop(items[2 * i], top));
      const view = doc.defaultView!;
      const timers = fakeTimers(doc);
      const libs = fakeLibs();
      // A state to keep, as another script could have set.
      view.history.replaceState({ kept: true }, '');
      setupImageGrid(libs.libs, doc);
      const replaced: unknown[][] = [];
      const replaceState = view.history.replaceState.bind(view.history);
      view.history.replaceState = (...args) => {
        replaced.push(args);
        replaceState(...args);
      };
      return {
        doc,
        items,
        timers,
        replaced,
        calls: libs.calls,
        lib: libs.scroll,
        address: () => view.location.href,
        scroll: () => view.dispatchEvent(new view.Event('scroll')),
      };
    };

    it('follows the last page in view, a while after the scrolling', () => {
      const { items, timers, replaced, address, scroll } = setup([
        -900, 300, 900, 1500,
      ]);
      // Not on its own, nor right away: a while after the scrolling
      // starts, however much there is in between.
      assert.equal(address(), PAGE_URL);
      scroll();
      scroll();
      assert.equal(address(), PAGE_URL);
      assert.equal(timers.pending.size, 1);
      assert.equal(timers.delays.length, 1);
      assert.ok(timers.delays[0] >= 100);
      timers.run();
      assert.equal(address(), 'http://localhost/browse/1?q=x');
      // Replacing the entry of the history, with its state.
      assert.deepEqual(replaced, [[{ kept: true }, '', '/browse/1?q=x']]);
      // Further down.
      setTop(items[4], 700);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/2?q=x');
      // And back up.
      setTop(items[2], 800);
      setTop(items[4], 1400);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/0?q=x');
      assert.equal(replaced.length, 3);
    });

    it('follows scrolling that never pauses', () => {
      const { items, timers, address, scroll } = setup([-900, 300, 900, 1500]);
      // As when dragging the scroll bar: each wait is from the first
      // scrolling after the one before, and sees where the page is then.
      scroll();
      setTop(items[4], 700);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/2?q=x');
      assert.equal(timers.pending.size, 0);
      setTop(items[6], 600);
      scroll();
      scroll();
      assert.equal(timers.pending.size, 1);
      timers.run();
      assert.equal(address(), 'http://localhost/browse/3?q=x');
      assert.equal(timers.delays.length, 2);
    });

    it('is set right away by a click during the wait', () => {
      const { doc, items, timers, replaced, address, scroll } = setup([
        -900, 300, 900, 1500,
      ]);
      const click = (element: Element) =>
        element.dispatchEvent(
          new doc.defaultView!.Event('click', { bubbles: true }),
        );
      // Without scrolling before, a click changes nothing.
      click(items[0]);
      assert.deepEqual(replaced, []);
      // A picture clicked right after scrolling: the page may be left
      // before the wait is over.
      scroll();
      click(items[0]);
      assert.equal(address(), 'http://localhost/browse/1?q=x');
      assert.equal(timers.pending.size, 0);
      // Any other link too, also one that stops the click from going on.
      setTop(items[4], 700);
      scroll();
      const link = doc.body.appendChild(doc.createElement('a'));
      link.addEventListener('click', (event) => event.stopPropagation());
      click(link);
      assert.equal(address(), 'http://localhost/browse/2?q=x');
      // Once only: the wait is over.
      timers.run();
      assert.equal(replaced.length, 2);
    });

    it('is left alone while the page in view is the same', () => {
      const { timers, replaced, address, scroll } = setup([
        -3000, -2000, -900, 300,
      ]);
      scroll();
      timers.run();
      assert.equal(address(), PAGE_URL);
      assert.deepEqual(replaced, []);
    });

    it('is left alone if no page has reached the window', () => {
      const { timers, replaced, scroll } = setup([900, 1500]);
      scroll();
      timers.run();
      assert.deepEqual(replaced, []);
    });

    it('follows the pages added later', (t) => {
      t.mock.method(console, 'log', () => {});
      const { doc, timers, calls, lib, address, scroll } = setup([
        -3000, -2000, -900, -300,
      ]);
      const append = calls.handlers.append as (
        response: unknown,
        path: string,
        items: Element[],
      ) => void;
      // Below the window, until the scrolling brings it in.
      const added = doc.createElement('a');
      setTop(added, 1000);
      // The library counts a page before adding it. The address is the
      // grid's up to that page, not the one the page came from.
      lib.pageIndex = 4;
      append(null, '/page/4?q=x', [added, doc.createElement('a')]);
      // A page without items changes nothing.
      lib.pageIndex = 5;
      append(null, '/page/5?q=x', []);
      setTop(added, 500);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/4?q=x');
    });

    it('follows a page added in the window, without scrolling', (t) => {
      t.mock.method(console, 'log', () => {});
      const { doc, timers, calls, lib, address } = setup([
        -3000, -2000, -900, -300,
      ]);
      const append = calls.handlers.append as (
        response: unknown,
        path: string,
        items: Element[],
      ) => void;
      const addPage = (top: number) => {
        const added = doc.createElement('a');
        setTop(added, top);
        lib.pageIndex += 1;
        append(null, `/page/${lib.pageIndex}?q=x`, [added]);
      };
      // In the window, as when the scrolling got to the end of the
      // grid before the page: a while after, as after scrolling.
      lib.pageIndex = 3;
      addPage(700);
      assert.equal(address(), PAGE_URL);
      assert.equal(timers.pending.size, 1);
      timers.run();
      assert.equal(address(), 'http://localhost/browse/4?q=x');
      // The next one, below the window: nothing to follow.
      addPage(1500);
      assert.equal(timers.pending.size, 0);
      assert.equal(address(), 'http://localhost/browse/4?q=x');
    });

    it('stays within the site, whatever the origin of the paths', () => {
      // As with a configured address of the site other than the one in
      // use: another origin can't be set (the browser refuses).
      const boot = PAGED.replace('/browse/0', 'http://other.example/browse/0');
      const { timers, address, scroll } = setup([-900, 300], false, boot);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/1?q=x');
    });

    it('is followed on the last page too', () => {
      const { timers, calls, address, scroll } = setup([-900, 300], true);
      assert.deepEqual(calls.scroll, []);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/1?q=x');
    });
  });

  it('counts the loaded images', (t) => {
    const log = t.mock.method(console, 'log', () => {}).mock;
    const doc = page(
      BOOT,
      '<div class="grid"></div><span id="howmany"></span>',
    );
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, doc);
    const append = calls.handlers.append as (
      response: unknown,
      path: string,
      items: { length: number },
    ) => void;
    append(null, '/browse/1', { length: 5 });
    assert.equal(doc.getElementById('howmany')?.textContent, '15');
    append(null, '/browse/2', { length: 2 });
    assert.equal(doc.getElementById('howmany')?.textContent, '17');
    assert.equal(log.callCount(), 2);
  });

  it('counts without a count element', (t) => {
    const log = t.mock.method(console, 'log', () => {}).mock;
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, page(BOOT));
    const append = calls.handlers.append as (
      response: unknown,
      path: string,
      items: { length: number },
    ) => void;
    append(null, '/browse/1', { length: 5 });
    assert.deepEqual(log.calls[0].arguments, ['now viewing', 15]);
  });

  it('logs failed page loads', (t) => {
    const errors = t.mock.method(console, 'error', () => {}).mock;
    const { libs, calls } = fakeLibs();
    setupImageGrid(libs, page(BOOT));
    const error = calls.handlers.error as (
      err: string,
      path: string,
      response?: { status: number },
    ) => void;
    // Without an answer (e.g. no network, or a redirect),
    error('boom', '/browse/1');
    assert.equal(errors.callCount(), 1);
    assert.ok((errors.calls[0].arguments as unknown[]).includes('/browse/1'));
    // and with an error from the server.
    error('boom', '/browse/2', { status: 503 });
    assert.equal(errors.callCount(), 2);
    assert.ok(
      (errors.calls[1].arguments as unknown[]).includes('(status 503)'),
    );
  });
});

describe('fixAspectRatio', () => {
  /** The aspect ratio of an item declaring `ar`, once its image loaded. */
  function fixed(ar: string | null, width: number, height: number) {
    const doc = page(null, gridWithItem(ar));
    const item = itemOf(doc);
    setNaturalSize(item.img, width, height);
    fixAspectRatio(item.img);
    return item.ar();
  }

  it('sets an undeclared aspect ratio', () => {
    assert.equal(fixed(null, 300, 200), '1.5000');
  });
  it('replaces a wrong aspect ratio', () => {
    assert.equal(fixed('1.5000', 200, 300), '0.6667');
    assert.equal(fixed('nonsense', 200, 300), '0.6667');
  });
  it('keeps a declared aspect ratio that is close enough', () => {
    // 3000×2000 scaled to 1024 pixels wide is 683 pixels tall.
    assert.equal(fixed('1.5000', 1024, 683), '1.5000');
    assert.equal(fixed('1.5000', 1024, 690), '1.5000');
    // The tolerance is relative: a panorama can be further off.
    assert.equal(fixed('4.0000', 4000, 1010), '4.0000');
  });
  it('replaces an aspect ratio of another common format', () => {
    // E.g. a 4:3 preview embedded in a 3:2 raw file.
    assert.equal(fixed('1.5000', 1024, 768), '1.3333');
    assert.equal(fixed('1.3333', 1024, 683), '1.4993');
  });
  it('ignores images that failed to load', () => {
    assert.equal(fixed('1.5000', 0, 0), '1.5000');
    assert.equal(fixed('1.5000', 300, 0), '1.5000');
    assert.equal(fixed('1.5000', 0, 300), '1.5000');
  });
  it('ignores images outside of a grid item', () => {
    const doc = page(null, '<img>');
    const img = doc.querySelector('img') as HTMLImageElement;
    setNaturalSize(img, 300, 200);
    fixAspectRatio(img);
    assert.equal(img.getAttribute('style'), null);
  });
});
