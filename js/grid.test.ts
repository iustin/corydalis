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

import {
  type GridPage,
  fixAspectRatio,
  gridSettings,
  pageAddress,
  pageInView,
  pageStarts,
  setupImageGrid,
} from './grid.ts';

/** The address of the test pages. */
const PAGE_URL = 'http://localhost/browse/3?q=x';

/** What a page with a grid has below it. */
const BELOW =
  '<div class="grid-loading" hidden></div>' +
  '<div class="grid-end" hidden></div>' +
  '<div class="grid-failed" hidden></div>' +
  '<div class="pagination"></div>';

/**
 * A page with a boot element with the given attributes, the body, and
 * what is below the grid.
 */
function page(bootAttrs: string | null, body = '<div class="grid"></div>') {
  const boot = bootAttrs === null ? '' : `<div id="boot" ${bootAttrs}></div>`;
  const virtualConsole = new VirtualConsole();
  virtualConsole.on('jsdomError', (error) => pageErrors.push(error));
  const dom = new JSDOM(`${boot}${body}${BELOW}`, {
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

/** A request that the fake server has not answered yet. */
type Waiting = {
  url: string;
  init: RequestInit;
  answer: (reply: Response | Error) => void;
};

/** Lets pending requests, and the handling of their replies, finish. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 0));

/**
 * A fake server for the further pages of the grid: a request waits
 * until the test answers it.
 */
function fakeServer() {
  const asked: Waiting[] = [];
  let answered = 0;
  const fetch = (url: string, init: RequestInit = {}) =>
    new Promise<Response>((resolve, reject) => {
      asked.push({
        url,
        init,
        answer: (reply) =>
          reply instanceof Error ? reject(reply) : resolve(reply),
      });
    });
  return {
    env: {
      request: { fetch: fetch as typeof globalThis.fetch, pageUrl: PAGE_URL },
    },
    asked,
    /** The addresses asked for so far. */
    urls: () => asked.map(({ url }) => url),
    /** Answers the oldest request that waits, and lets it be handled. */
    async answer(reply: GridPage | Response | Error) {
      assert.ok(answered < asked.length, 'no request waits');
      asked[answered++].answer(
        reply instanceof Response || reply instanceof Error
          ? reply
          : Response.json(reply),
      );
      await settle();
    },
  };
}

/** The messages below the grid that are shown. */
const shownBelow = (doc: Document) =>
  ['grid-loading', 'grid-end', 'grid-failed', 'pagination'].filter(
    (name) => !doc.querySelector<HTMLElement>(`.${name}`)!.hidden,
  );

/** The HTML of the given number of items. */
const itemsHtml = (count: number) =>
  '<a class="grid-item"><img></a>\n'.repeat(count);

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
  return `<div class="grid">${itemsHtml(count)}</div>`;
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
          'data-path-url="/browse/0?q=x" data-next-page="/page/3?q=x" ' +
            'data-page-index="2" data-initial-count="30" data-page-size="16"',
        ),
      ),
      {
        pathUrl: '/browse/0?q=x',
        nextPage: '/page/3?q=x',
        pageIndex: 2,
        initialCount: 30,
        pageSize: 16,
      },
    );
  });

  it('has defaults', () => {
    assert.deepEqual(gridSettings(boot('')), {
      pathUrl: '',
      nextPage: null,
      pageIndex: 0,
      initialCount: 0,
      pageSize: 0,
    });
  });
});

describe('pageAddress', () => {
  it('replaces the page number of the first page', () => {
    assert.equal(pageAddress('/browse/0?q=x', 0), '/browse/0?q=x');
    assert.equal(pageAddress('/browse/0?q=x', 12), '/browse/12?q=x');
  });
  it('replaces nothing in the search', () => {
    assert.equal(pageAddress('/browse/0?q=/0?', 3), '/browse/3?q=/0?');
  });
});

describe('pageStarts', () => {
  const settings = {
    pathUrl: '/browse/0?q=x',
    nextPage: null,
    pageIndex: 2,
    initialCount: 5,
    pageSize: 2,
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
  const LAST =
    'data-path-url="/browse/0?q=x" data-page-index="3" ' +
    'data-initial-count="10"';
  const BOOT = `${LAST} data-next-page="/page/4?q=x"`;

  it('does nothing without a boot element or grid', () => {
    for (const doc of [page(null), page(BOOT, '')]) {
      const server = fakeServer();
      setupImageGrid(server.env, doc);
      assert.deepEqual(server.asked, []);
      assert.deepEqual(shownBelow(doc), ['pagination']);
    }
  });

  it('corrects the aspect ratio of the pictures already loaded', () => {
    const doc = page(BOOT, gridWithItem('1.5000'));
    const { img, ar } = itemOf(doc);
    setNaturalSize(img, 200, 300);
    setupImageGrid(fakeServer().env, doc);
    assert.equal(ar(), '0.6667');
  });

  it('leaves the pictures still loading alone', () => {
    const doc = page(BOOT, gridWithItem('1.5000'));
    const { img, ar } = itemOf(doc);
    // Its size can be known before it has loaded: left to its load event.
    setNaturalSize(img, 200, 300);
    setLoading(img);
    setupImageGrid(fakeServer().env, doc);
    assert.equal(ar(), '1.5000');
  });

  it('corrects the aspect ratio of the pictures as they load', () => {
    const doc = page(BOOT, gridWithItem(null));
    const { img, ar } = itemOf(doc);
    setLoading(img);
    setupImageGrid(fakeServer().env, doc);
    assert.equal(ar(), '');
    setNaturalSize(img, 400, 100);
    const Event = doc.defaultView!.Event;
    img.dispatchEvent(new Event('load'));
    assert.equal(ar(), '4.0000');
  });

  it('corrects the pictures of further pages', () => {
    const doc = page(BOOT);
    setupImageGrid(fakeServer().env, doc);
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
    setupImageGrid(fakeServer().env, doc);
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
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    assert.deepEqual(server.urls(), ['/page/4?q=x']);
    // As JSON, so that the server doesn't answer with the login page.
    const headers = server.asked[0].init.headers as Record<string, string>;
    assert.equal(headers.Accept, 'application/json');
    assert.deepEqual(shownBelow(doc), ['grid-loading']);
  });

  it('loads nothing right away if two window heights are below the window', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 2304);
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    assert.deepEqual(server.asked, []);
    // The link to the next page is for browsers without scripts.
    assert.deepEqual(shownBelow(doc), []);
  });

  it('loads another page when the scrolling comes near the end', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 5000);
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    const scroll = () =>
      doc.defaultView!.dispatchEvent(new doc.defaultView!.Event('scroll'));
    scroll();
    assert.equal(server.asked.length, 0);
    setGridBottom(doc, 2000);
    scroll();
    assert.equal(server.asked.length, 1);
  });

  it('loads another page if the loaded pictures make the grid shorter', () => {
    const doc = page(BOOT, gridWithItem('1.5000'));
    setGridBottom(doc, 5000);
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    const { img } = itemOf(doc);
    const load = () => img.dispatchEvent(new doc.defaultView!.Event('load'));
    setNaturalSize(img, 200, 300);
    // Long enough, also after the correction: nothing to do.
    load();
    assert.equal(server.asked.length, 0);
    // The correction made the grid too short.
    setGridBottom(doc, 2000);
    load();
    assert.equal(server.asked.length, 1);
  });

  it('loads another page if the window grows', () => {
    const doc = page(BOOT);
    setGridBottom(doc, 2400);
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    const view = doc.defaultView!;
    const resize = () => view.dispatchEvent(new view.Event('resize'));
    resize();
    assert.equal(server.asked.length, 0);
    Object.defineProperty(view, 'innerHeight', { value: 900 });
    resize();
    assert.equal(server.asked.length, 1);
  });

  it('asks for one page at a time, until enough is loaded', async (t) => {
    t.mock.method(console, 'log', () => {});
    const doc = page(BOOT, gridWithItems(2));
    setGridBottom(doc, 2000);
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    const scroll = () =>
      doc.defaultView!.dispatchEvent(new doc.defaultView!.Event('scroll'));
    scroll();
    assert.deepEqual(server.urls(), ['/page/4?q=x']);
    // Not enough yet: the page after it, from where the server says.
    await server.answer({ html: itemsHtml(3), next: '/page/five' });
    assert.deepEqual(server.urls(), ['/page/4?q=x', '/page/five']);
    assert.deepEqual(shownBelow(doc), ['grid-loading']);
    // Enough, until the scrolling.
    setGridBottom(doc, 5000);
    await server.answer({ html: itemsHtml(1), next: '/page/six' });
    assert.equal(server.asked.length, 2);
    assert.deepEqual(shownBelow(doc), []);
    assert.equal(doc.querySelectorAll('.grid > .grid-item').length, 6);
    setGridBottom(doc, 2000);
    scroll();
    assert.deepEqual(server.urls().slice(2), ['/page/six']);
  });

  it('adds the items of a page after those there are, in order', async (t) => {
    t.mock.method(console, 'log', () => {});
    const doc = page(
      BOOT,
      '<div class="grid"><a class="grid-item">1</a></div>',
    );
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    await server.answer({
      html: '<a class="grid-item">2</a><a class="grid-item">3</a>',
      next: null,
    });
    const items = [...doc.querySelectorAll('.grid > .grid-item')];
    assert.deepEqual(
      items.map((item) => item.textContent),
      ['1', '2', '3'],
    );
  });

  it('loads nothing after the last page, and says so', async (t) => {
    t.mock.method(console, 'log', () => {});
    const doc = page(BOOT);
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    await server.answer({ html: itemsHtml(1), next: null });
    assert.deepEqual(shownBelow(doc), ['grid-end']);
    doc.defaultView!.dispatchEvent(new doc.defaultView!.Event('scroll'));
    assert.equal(server.asked.length, 1);
    assert.deepEqual(shownBelow(doc), ['grid-end']);
  });

  it('sets up no loading of pages on the last page', () => {
    // A grid that ends in the window.
    const doc = page(LAST, gridWithItem(null));
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    // The page says itself that there are no more pictures.
    assert.deepEqual(shownBelow(doc), ['pagination']);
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
    assert.deepEqual(server.asked, []);
  });

  describe('the address', () => {
    // Pages of two items; the address of the test pages is page 3's.
    const PAGED_LAST =
      'data-path-url="/browse/0?q=x" data-page-index="3" ' +
      'data-initial-count="8" data-page-size="2"';
    const PAGED = `${PAGED_LAST} data-next-page="/page/4?q=x"`;
    /**
     * Sets up the grid, with a page for each of the given tops, starting
     * there, and enough of the grid below the window.
     */
    const setup = (tops: number[], boot = PAGED) => {
      const doc = page(boot, gridWithItems(2 * tops.length));
      setGridBottom(doc, 5000);
      const items = doc.querySelectorAll('.grid-item');
      tops.forEach((top, i) => setTop(items[2 * i], top));
      const view = doc.defaultView!;
      const timers = fakeTimers(doc);
      const server = fakeServer();
      // A state to keep, as another script could have set.
      view.history.replaceState({ kept: true }, '');
      setupImageGrid(server.env, doc);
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
        server,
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

    /**
     * Has the grid load a page with an item for each of the given tops,
     * starting there. The page arrives a while after the scrolling that
     * asked for it, so the address has followed that already.
     */
    const addPage = async (
      { doc, server, scroll, timers }: ReturnType<typeof setup>,
      tops: number[],
    ) => {
      setGridBottom(doc, 0);
      scroll();
      timers.run();
      setGridBottom(doc, 5000);
      // The items have no layout: each is where its style says.
      const proto = doc.defaultView!.HTMLElement.prototype;
      proto.getBoundingClientRect = function (this: HTMLElement) {
        return { top: parseInt(this.style.top, 10) } as DOMRect;
      };
      await server.answer({
        html: tops.map((top) => `<a style="top: ${top}px"></a>`).join(''),
        next: '/page/next',
      });
    };

    it('follows the pages added later', async (t) => {
      t.mock.method(console, 'log', () => {});
      const grid = setup([-3000, -2000, -900, -300]);
      const { doc, timers, address, scroll } = grid;
      // Below the window, until the scrolling brings it in. The address
      // is the grid's up to that page, not the one the page came from.
      await addPage(grid, [1000, 1000]);
      // A page without items changes nothing.
      await addPage(grid, []);
      timers.run();
      assert.equal(address(), PAGE_URL);
      setTop(doc.querySelectorAll('.grid > a')[8], 500);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/4?q=x');
    });

    it('follows a page added in the window, without scrolling', async (t) => {
      t.mock.method(console, 'log', () => {});
      const grid = setup([-3000, -2000, -900, -300]);
      const { doc, timers, address, scroll } = grid;
      // In the window, as when the scrolling got to the end of the
      // grid before the page: a while after, as after scrolling.
      await addPage(grid, [700]);
      assert.equal(address(), PAGE_URL);
      assert.equal(timers.pending.size, 1);
      timers.run();
      assert.equal(address(), 'http://localhost/browse/4?q=x');
      // The next one, below the window: nothing to follow.
      await addPage(grid, [1500]);
      assert.equal(timers.pending.size, 0);
      assert.equal(address(), 'http://localhost/browse/4?q=x');
      // Until it is scrolled to.
      setTop(doc.querySelectorAll('.grid > a')[9], 500);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/5?q=x');
    });

    it('stays within the site, whatever the origin of the paths', () => {
      // As with a configured address of the site other than the one in
      // use: another origin can't be set (the browser refuses).
      const boot = PAGED.replace('/browse/0', 'http://other.example/browse/0');
      const { timers, address, scroll } = setup([-900, 300], boot);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/1?q=x');
    });

    it('is followed on the last page too', () => {
      const { timers, address, scroll } = setup([-900, 300], PAGED_LAST);
      scroll();
      timers.run();
      assert.equal(address(), 'http://localhost/browse/1?q=x');
    });
  });

  it('counts the loaded images', async (t) => {
    const log = t.mock.method(console, 'log', () => {}).mock;
    const doc = page(
      BOOT,
      '<div class="grid"></div><span id="howmany"></span>',
    );
    const server = fakeServer();
    setupImageGrid(server.env, doc);
    await server.answer({ html: itemsHtml(5), next: '/page/5' });
    assert.equal(doc.getElementById('howmany')?.textContent, '15');
    await server.answer({ html: itemsHtml(2), next: null });
    assert.equal(doc.getElementById('howmany')?.textContent, '17');
    assert.equal(log.callCount(), 2);
  });

  it('counts without a count element', async (t) => {
    const log = t.mock.method(console, 'log', () => {}).mock;
    const server = fakeServer();
    setupImageGrid(server.env, page(BOOT));
    await server.answer({ html: itemsHtml(5), next: null });
    assert.deepEqual(log.calls[0].arguments, ['now viewing', 15]);
  });

  for (const [what, reply] of [
    // Without an answer (e.g. no network),
    ['no answer', new TypeError('Failed to fetch')],
    // with an error from the server (e.g. the session has ended),
    ['an error', new Response('no', { status: 401 })],
    // and with an answer that isn't a page of the grid.
    ['a page that is no JSON', new Response('<html></html>')],
    ['a reply without items', Response.json({ next: null })],
    ['a reply without the next page', Response.json({ html: '' })],
  ] as const) {
    it(`does not take ${what} for the last page`, async (t) => {
      const errors = t.mock.method(console, 'error', () => {}).mock;
      const doc = page(BOOT, gridWithItems(2));
      const server = fakeServer();
      setupImageGrid(server.env, doc);
      await server.answer(reply);
      assert.deepEqual(shownBelow(doc), ['grid-failed']);
      assert.equal(doc.querySelectorAll('.grid-item').length, 2);
      assert.equal(errors.callCount(), 1);
      assert.ok(
        (errors.calls[0].arguments as unknown[]).includes('/page/4?q=x'),
      );
      // Nothing more is asked for, until the page is loaded again.
      doc.defaultView!.dispatchEvent(new doc.defaultView!.Event('scroll'));
      assert.equal(server.asked.length, 1);
      assert.deepEqual(shownBelow(doc), ['grid-failed']);
    });
  }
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
