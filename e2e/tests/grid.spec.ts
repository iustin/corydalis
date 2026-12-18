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

// The image grid of the browse page (js/grid.ts, and the .grid rules
// in css/basic.css): the pictures are in rows that fill the width, in
// the order of the search, and further pages are loaded as needed.

import { test, expect, FOLDER, type Page } from './fixtures';

const GRID_URL = '/search/images/grid/0';
/** The number of images per page (`pagesize` in the sample settings). */
const PAGE_SIZE = 16;
type Item = {
  name: string;
  left: number;
  right: number;
  top: number;
  height: number;
};

/**
 * The grid's box, the space it leaves between pictures, and its items
 * in document order, grouped in rows by their top edge.
 */
async function layout(
  page: Page,
): Promise<{ left: number; right: number; gap: number; rows: Item[][] }> {
  return page.$eval('.grid', (grid) => {
    const rows: Item[][] = [];
    for (const item of grid.querySelectorAll('.grid-item')) {
      const r = item.getBoundingClientRect();
      const row = rows[rows.length - 1];
      const it = {
        name: item.querySelector('img')!.alt,
        left: r.left,
        right: r.right,
        top: r.top,
        height: r.height,
      };
      if (row && Math.abs(row[0].top - r.top) < 1) row.push(it);
      else rows.push([it]);
    }
    const box = grid.getBoundingClientRect();
    const style = getComputedStyle(grid);
    // The same between rows as between the pictures of a row.
    if (style.rowGap !== style.columnGap) throw new Error('uneven gaps');
    return {
      left: box.left,
      right: box.right,
      gap: parseFloat(style.columnGap),
      rows,
    };
  });
}

/**
 * The space around the grid is the space between its pictures: to the
 * sides of the window, and to the element above it (below it there are
 * only messages, hidden until needed).
 */
async function expectEvenSpace(page: Page, gap: number) {
  expect(gap).toBeGreaterThan(0);
  const around = await page.$eval('.grid', (grid) => {
    const box = grid.getBoundingClientRect();
    const above = grid.previousElementSibling!.getBoundingClientRect();
    return {
      left: box.left,
      right: document.documentElement.clientWidth - box.right,
      top: box.top - above.bottom,
    };
  });
  for (const side of ['left', 'right', 'top'] as const) {
    expect(around[side], side).toBeCloseTo(gap, 0);
  }
}

const items = (page: Page) => page.locator('.grid > .grid-item');

/** The address of the pages the script asks for, each alone. */
const PAGE_PATH = /\/search\/images\/grid-page\/(\d+)$/;

/**
 * Leaves the grid with its first page, for the tests about the layout
 * of a page: the grid asks for further pages ahead of the scrolling, so
 * otherwise also right after the first one. The script's requests get
 * a page without pictures, which the grid takes as the end.
 */
async function noFurtherPages(page: Page): Promise<void> {
  await page.route(
    (url) => PAGE_PATH.test(url.pathname),
    (route) => route.fulfill({ contentType: 'text/html', body: '<html>' }),
  );
}

/** How far the grid ends below the window, in window heights. */
const gridBelowWindow = (page: Page) =>
  page.$eval(
    '.grid',
    (grid) => grid.getBoundingClientRect().bottom / innerHeight - 1,
  );

test('the pictures fill each row, in order', async ({ page }) => {
  await noFurtherPages(page);
  await page.goto(GRID_URL);
  await expect(items(page)).toHaveCount(PAGE_SIZE);
  const { left, right, gap, rows } = await layout(page);
  expect(rows.length).toBeGreaterThan(1);
  // The last row has what is left, so it doesn't have to be full.
  for (const row of rows.slice(0, -1)) {
    expect(row.length).toBeGreaterThan(1);
    expect(row[0].left).toBeCloseTo(left, 0);
    expect(row[row.length - 1].right).toBeCloseTo(right, 0);
    row.forEach((item, i) => {
      expect(item.height).toBeCloseTo(row[0].height, 0);
      // Left to right in document order, a gap apart.
      if (i > 0) expect(item.left).toBeCloseTo(row[i - 1].right + gap, 0);
    });
  }
  // The last row isn't stretched to fill the width: it starts at the
  // left, at the target row height (a fifth of the window's width),
  // so no taller than the others.
  const last = rows[rows.length - 1];
  expect(last[0].left).toBeCloseTo(left, 0);
  expect(last[last.length - 1].right).toBeLessThan(right - 1);
  expect(last[0].height).toBeCloseTo(0.2 * page.viewportSize()!.width, 0);
  expect(last[0].height).toBeLessThan(rows[0][0].height + 1);
  // The rows follow each other downwards, a gap apart, so reading the
  // rows gives the pictures in document order.
  rows.forEach((row, i) => {
    if (i === 0) return;
    const above = rows[i - 1][0];
    expect(row[0].top).toBeCloseTo(above.top + above.height + gap, 0);
  });
  await expectEvenSpace(page, gap);
  // The corners of a picture are rounded, a little: the very corner of
  // its box isn't part of it, a few pixels in is.
  const corner = (inset: number) =>
    items(page)
      .first()
      .evaluate((item, d) => {
        const box = item.getBoundingClientRect();
        const at = document.elementFromPoint(box.left + d, box.top + d);
        return item.contains(at);
      }, inset);
  expect(await corner(0.5)).toBe(false);
  expect(await corner(gap)).toBe(true);
  // A picture is shown whole: its box has its proportions.
  const first = items(page).first().locator('img');
  await expect
    .poll(() => first.evaluate((i: HTMLImageElement) => i.naturalWidth))
    .toBeGreaterThan(0);
  const [natural, shown] = await first.evaluate((i: HTMLImageElement) => [
    i.naturalWidth / i.naturalHeight,
    i.clientWidth / i.clientHeight,
  ]);
  expect(Math.abs(shown / natural - 1)).toBeLessThan(0.02);
});

// The sample pictures all have the same proportions, so these tests
// change the proportions an item declares, as the server does for a
// portrait or a panorama.
const setAspectRatio = async (page: Page, index: number, ar: number) => {
  const item = items(page).nth(index);
  // Once its picture has loaded, as the page sets an item to the
  // proportions of its picture then.
  await item.locator('img').evaluate(async (img: HTMLImageElement) => {
    img.loading = 'eager';
    if (img.complete) return;
    await new Promise((resolve) => {
      img.addEventListener('load', resolve, { once: true });
      img.addEventListener('error', resolve, { once: true });
    });
  });
  await item.evaluate((element: HTMLElement, value) => {
    element.style.setProperty('--ar', `${value}`);
  }, ar);
};

/**
 * Holds back the pictures of the grid, until the function returned is
 * called.
 */
async function holdPictures(page: Page): Promise<() => Promise<void>> {
  const held: (() => Promise<void>)[] = [];
  let holding = true;
  await page.route('**/image/bytes/**', async (route) => {
    if (holding) held.push(() => route.continue());
    else await route.continue();
  });
  return async () => {
    holding = false;
    await Promise.all(held.map((release) => release()));
  };
}

/** The numbers of the further pages the page asks for, in order. */
function furtherPages(page: Page): number[] {
  const pages: number[] = [];
  page.on('request', (request) => {
    const match = PAGE_PATH.exec(new URL(request.url()).pathname);
    if (match) pages.push(Number(match[1]));
  });
  return pages;
}

test('pictures of other proportions keep the rows full', async ({ page }) => {
  await noFurtherPages(page);
  await page.goto(GRID_URL);
  await expect(items(page)).toHaveCount(PAGE_SIZE);
  await setAspectRatio(page, 1, 0.5);
  const { left, right, rows } = await layout(page);
  const row = rows[0];
  // A narrower picture makes room for one more.
  expect(row.length).toBeGreaterThan(rows[1].length);
  expect(row[0].left).toBeCloseTo(left, 0);
  expect(row[row.length - 1].right).toBeCloseTo(right, 0);
  for (const item of row) {
    expect(item.height).toBeCloseTo(row[0].height, 0);
  }
  const proportions = (item: Item) => (item.right - item.left) / item.height;
  expect(proportions(row[1])).toBeCloseTo(0.5, 1);
  // Within limits: a very tall picture isn't a sliver.
  await setAspectRatio(page, 1, 0.01);
  expect(proportions((await layout(page)).rows[0][1])).toBeCloseTo(0.2, 1);
});

test('a picture alone in its row is not stretched to fill it', async ({
  page,
}) => {
  await noFurtherPages(page);
  await page.goto(GRID_URL);
  await expect(items(page)).toHaveCount(PAGE_SIZE);
  // A panorama wider than the grid at the target row height takes a
  // row of its own, leaving the picture before it alone in its row.
  // This one is beyond the limit on proportions, 12 to 1.
  await setAspectRatio(page, 1, 20);
  const { left, right, rows } = await layout(page);
  expect(rows[0].length).toBe(1);
  expect(rows[1].length).toBe(1);
  // The lone picture is at the limit (twice the target row height,
  // which is a fifth of the window's width, or half the window's
  // height), and centred.
  const [lone] = rows[0];
  const { width, height } = page.viewportSize()!;
  const limit = Math.max(2 * 0.2 * width, height / 2);
  expect(lone.height).toBeCloseTo(limit, 0);
  expect(lone.left - left).toBeGreaterThan(1);
  expect(lone.left - left).toBeCloseTo(right - lone.right, 0);
  // The panorama fills its row, shrunk to the width of the grid.
  const [panorama] = rows[1];
  expect(panorama.left).toBeCloseTo(left, 0);
  expect(panorama.right).toBeCloseTo(right, 0);
  expect(panorama.height).toBeCloseTo((right - left) / 12, 0);
});

test.describe('on a tablet', () => {
  test.use({ viewport: { width: 820, height: 1000 } });

  test('the rows are laid out before the pictures load', async ({ page }) => {
    // Hold the pictures back, so that only what the server declares (the
    // target row height, and the proportions of each picture) can shape
    // the rows.
    const release = await holdPictures(page);
    await noFurtherPages(page);
    await page.goto(GRID_URL, { waitUntil: 'domcontentloaded' });
    await expect(items(page)).toHaveCount(PAGE_SIZE);
    const { left, right, rows } = await layout(page);
    // The last row isn't stretched.
    for (const row of rows.slice(0, -1)) {
      // Three per row at this width's target row height; the style
      // sheet's default height would give two.
      expect(row.length).toBe(3);
      expect(row[0].left).toBeCloseTo(left, 0);
      expect(row[2].right).toBeCloseTo(right, 0);
      for (const item of row) {
        // The proportions of the sample pictures (320 by 240), not the
        // style sheet's default ones.
        expect((item.right - item.left) / item.height).toBeCloseTo(4 / 3, 1);
      }
    }
    expect(
      await items(page)
        .first()
        .locator('img')
        .evaluate((i: HTMLImageElement) => i.complete && i.naturalWidth > 0),
    ).toBe(false);
    await release();
  });
});

test('a picture of other proportions than declared gets its own', async ({
  page,
}) => {
  // As for a picture whose metadata is wrong, or missing: the item is
  // corrected once the picture has loaded.
  const release = await holdPictures(page);
  await noFurtherPages(page);
  await page.goto(GRID_URL, { waitUntil: 'domcontentloaded' });
  await expect(items(page)).toHaveCount(PAGE_SIZE);
  const first = items(page).first();
  const proportions = () =>
    first.evaluate((item) => item.clientWidth / item.clientHeight);
  await first.evaluate((item: HTMLElement) => {
    item.style.setProperty('--ar', '0.5');
  });
  expect(await proportions()).toBeCloseTo(0.5, 1);
  await release();
  // The sample pictures are 320 by 240.
  await expect.poll(proportions).toBeCloseTo(4 / 3, 1);
});

test.describe('on a phone', () => {
  test.use({ viewport: { width: 390, height: 844 } });

  test('every picture is as wide as the grid', async ({ page }) => {
    await noFurtherPages(page);
    await page.goto(GRID_URL);
    await expect(items(page)).toHaveCount(PAGE_SIZE);
    // Portrait pictures: two after each other, and the last picture,
    // which a row wouldn't stretch to the width.
    await setAspectRatio(page, 0, 2 / 3);
    await setAspectRatio(page, 1, 2 / 3);
    await setAspectRatio(page, PAGE_SIZE - 1, 2 / 3);
    const { left, right, gap, rows } = await layout(page);
    expect(rows.length).toBe(PAGE_SIZE);
    for (const row of rows) {
      expect(row.length).toBe(1);
      expect(row[0].left).toBeCloseTo(left, 0);
      expect(row[0].right).toBeCloseTo(right, 0);
    }
    // As far from each other as from the sides of the screen.
    rows.forEach(([item], i) => {
      if (i === 0) return;
      const [above] = rows[i - 1];
      expect(item.top).toBeCloseTo(above.top + above.height + gap, 0);
    });
    await expectEvenSpace(page, gap);
    // Each with its proportions: the portrait ones, and the sample's
    // landscape ones.
    const proportions = rows.map(
      ([item]) => (item.right - item.left) / item.height,
    );
    expect(proportions[0]).toBeCloseTo(2 / 3, 1);
    expect(proportions[1]).toBeCloseTo(2 / 3, 1);
    expect(proportions[2]).toBeCloseTo(4 / 3, 1);
    expect(proportions[PAGE_SIZE - 1]).toBeCloseTo(2 / 3, 1);
  });

  test('a very tall picture is not taller than the screen', async ({
    page,
  }) => {
    await noFurtherPages(page);
    await page.goto(GRID_URL);
    await expect(items(page)).toHaveCount(PAGE_SIZE);
    // Two after each other, narrow enough to fit side by side.
    await setAspectRatio(page, 1, 0.25);
    await setAspectRatio(page, 2, 0.25);
    const { left, right, rows } = await layout(page);
    expect(rows.length).toBe(PAGE_SIZE);
    // Four fifths of the screen's height, with its proportions, centred.
    const { height } = page.viewportSize()!;
    for (const [tall] of [rows[1], rows[2]]) {
      expect(tall.height).toBeCloseTo(0.8 * height, 0);
      expect((tall.right - tall.left) / tall.height).toBeCloseTo(0.25, 2);
      expect(tall.left - left).toBeGreaterThan(1);
      expect(tall.left - left).toBeCloseTo(right - tall.right, 0);
    }
  });
});

/**
 * Checks that the grid has loaded further pages, in order, until two
 * window heights of it are below the window, and no more: the last one
 * was needed. Returns the number of pictures.
 */
async function expectLoadedAhead(
  page: Page,
  further: number[],
): Promise<number> {
  await expect.poll(() => gridBelowWindow(page)).toBeGreaterThanOrEqual(2);
  await page.waitForLoadState('networkidle');
  const count = await items(page).count();
  // The pages after the one shown, each once.
  expect(further).toEqual(further.map((_, i) => i + 1));
  expect(count).toBe((further.length + 1) * PAGE_SIZE);
  await expect(page.locator('#howmany')).toHaveText(`${count}`);
  // Without the last page, less was below the window.
  const lastPageStart = await items(page)
    .nth(count - PAGE_SIZE)
    .evaluate((item) => item.getBoundingClientRect().top / innerHeight - 1);
  expect(lastPageStart).toBeLessThan(2);
  return count;
}

test('further pages are loaded ahead of the scrolling', async ({ page }) => {
  const further = furtherPages(page);
  await page.goto(GRID_URL);
  // The first page more than fills the window, but leaves less than
  // two window heights below it, so more is loaded right away.
  const first = await expectLoadedAhead(page, further);
  expect(first).toBeGreaterThan(PAGE_SIZE);
  // Scrolling until a window height and a half is left below is too
  // little again, long before the end of the grid is in sight.
  const below = await gridBelowWindow(page);
  await page.mouse.wheel(0, (below - 1.5) * page.viewportSize()!.height);
  await expect.poll(() => items(page).count()).toBeGreaterThan(first);
  await expectLoadedAhead(page, further);
  // The new pictures continue the rows: the rows that were the last
  // ones are full now.
  const { right, rows } = await layout(page);
  for (const row of rows.slice(0, -1)) {
    expect(row[row.length - 1].right).toBeCloseTo(right, 0);
  }
  // No picture twice.
  const names = rows.flat().map((item) => item.name);
  expect(new Set(names).size).toBe(names.length);
  // The address follows the page being looked at.
  await page.mouse.wheel(0, 30_000);
  await expect(page).toHaveURL(/\/search\/images\/grid\/[1-9]/);
});

test('the script asks for pages only at their own address', async ({
  page,
}) => {
  // The grid's address has all the pages up to the one in it, for the
  // browser: a browser could answer the script's request for it with
  // what it kept for that address, which the grid would add again.
  const atGridAddress: string[] = [];
  page.on('request', (request) => {
    if (request.resourceType() === 'document') return;
    if (/\/search\/images\/grid\//.test(new URL(request.url()).pathname))
      atGridAddress.push(request.url());
  });
  const further = furtherPages(page);
  await page.goto(GRID_URL);
  await expect(async () => {
    await page.mouse.wheel(0, 30_000);
    await expect(items(page)).toHaveCount(120, { timeout: 300 });
  }).toPass();
  await page.waitForLoadState('networkidle');
  expect(further).toEqual([1, 2, 3, 4, 5, 6, 7]);
  expect(atGridAddress).toEqual([]);
  // Each picture once, and the address is still the grid's.
  const names = await items(page)
    .locator('img')
    .evaluateAll((imgs) => imgs.map((img) => (img as HTMLImageElement).alt));
  expect(new Set(names).size).toBe(120);
  // To the end of the grid again: the last pages can come in one after
  // the other after the last scrolling, the last one below the window,
  // which the address follows only once scrolled to.
  await page.mouse.wheel(0, 30_000);
  await expect(page).toHaveURL(/\/search\/images\/grid\/7\?/);
});

test('a page added in the window moves the address to it', async ({ page }) => {
  await page.goto(GRID_URL);
  await page.waitForLoadState('networkidle');
  const count = await items(page).count();
  // Whole pages, and not all of them: there is a next page to hold back.
  expect(count % PAGE_SIZE).toBe(0);
  expect(count).toBeLessThan(120);
  const last = count / PAGE_SIZE - 1;
  // The next page is held back while the window goes to the end of the
  // grid, faster than the page loads; the ones after it are taken as
  // the end, so that only that page is added.
  let release = () => {};
  const held = new Promise<void>((resolve) => (release = resolve));
  let asked = 0;
  await page.route(
    (url) => PAGE_PATH.test(url.pathname),
    async (route) => {
      if (asked++ > 0) {
        await route.fulfill({ contentType: 'text/html', body: '<html>' });
        return;
      }
      await held;
      await route.continue();
    },
  );
  await page.evaluate(() =>
    scrollTo({ top: document.body.scrollHeight, behavior: 'instant' }),
  );
  await expect(
    page.locator('.page-load-status .infinite-scroll-request'),
  ).toBeVisible();
  await expect(page).toHaveURL(new RegExp(`/search/images/grid/${last}\\?`));
  const scrolled = await page.evaluate(() => scrollY);
  release();
  await expect(items(page)).toHaveCount(count + PAGE_SIZE);
  // The page starts in the window, which hasn't moved.
  expect(await page.evaluate(() => scrollY)).toBe(scrolled);
  expect(
    await items(page)
      .nth(count)
      .evaluate((item) => item.getBoundingClientRect().top < innerHeight),
  ).toBe(true);
  await expect(page).toHaveURL(
    new RegExp(`/search/images/grid/${last + 1}\\?`),
  );
});

test.describe('in a tall window', () => {
  test.use({ viewport: { width: 1280, height: 3000 } });

  test('a search that fits on a page asks for no other', async ({ page }) => {
    const further = furtherPages(page);
    // A folder of the sample library: six pictures.
    await page.goto(
      `${GRID_URL}?q=${encodeURIComponent(`folder="${FOLDER}"`)}`,
    );
    await expect(items(page)).toHaveCount(6);
    await expect(page.locator('#howmany')).toHaveText('6');
    // The grid ends inside the window, but there is nothing more to
    // load, as the page says.
    expect(
      await page.$eval('.grid', (grid) => grid.clientHeight < innerHeight),
    ).toBe(true);
    await page.waitForLoadState('networkidle');
    const end = page.locator('.pagination');
    await expect(end).toBeVisible();
    await expect(end).toHaveText(/No more images/);
    await expect(page.locator('.page-load-status')).toBeHidden();
    expect(further).toEqual([]);
  });

  test('loads pages until enough is below the window', async ({ page }) => {
    const further = furtherPages(page);
    // The second page is held back, to see the page say that it is
    // loading it.
    let release = () => {};
    const held = new Promise<void>((resolve) => (release = resolve));
    await page.route(/\/search\/images\/grid-page\/1\b/, async (route) => {
      await held;
      await route.continue();
    });
    await page.goto(GRID_URL);
    await expect(
      page.locator('.page-load-status .infinite-scroll-request'),
    ).toBeVisible();
    // The first page doesn't even fill the window.
    expect(await gridBelowWindow(page)).toBeLessThan(0);
    release();
    // Without scrolling, pages are loaded until two window heights of
    // the grid are below the window.
    await expectLoadedAhead(page, further);
    // No picture twice.
    const names = (await layout(page)).rows.flat().map((item) => item.name);
    expect(new Set(names).size).toBe(names.length);
  });
});

test('stops at the last page', async ({ page }) => {
  const further = furtherPages(page);
  // The page before the last, of the 120 pictures of the sample
  // library: the document has all the pages up to it.
  const last = Math.ceil(120 / PAGE_SIZE) - 1;
  await page.goto(GRID_URL.replace(/0$/, `${last - 1}`));
  await expect(items(page)).toHaveCount(last * PAGE_SIZE);
  await page.waitForLoadState('networkidle');
  expect(further).toEqual([]);
  // Near the end, the last page is added. It says that it is the last,
  // so nothing is asked for after it, and the page says so.
  await page.mouse.wheel(0, 100_000);
  await expect(items(page)).toHaveCount(120);
  await expect(
    page.locator('.page-load-status .infinite-scroll-last'),
  ).toBeVisible();
  await page.waitForLoadState('networkidle');
  expect(further).toEqual([last]);
});

/** The requests of the page that have no reply yet. */
function requestsInFlight(page: Page): Set<unknown> {
  const pending = new Set<unknown>();
  page.on('request', (request) => pending.add(request));
  page.on('requestfinished', (request) => pending.delete(request));
  page.on('requestfailed', (request) => pending.delete(request));
  return pending;
}

test('a page that fails to load is not taken for the last one', async ({
  page,
  context,
  consoleErrors,
}) => {
  // The page may load while the server's start-up scan still runs: the
  // rescan button then follows it, asking the server for its status
  // again and again. The scan is shown as done, so that the page asks
  // for nothing by itself once it has loaded (see below for why).
  await page.route('**/status/rescan', (route) =>
    route.fulfill({
      json: {
        html: '<button class="btn btn-light" type="submit" form="rescan-form">Rescan</button>',
        active: false,
      },
    }),
  );
  const inFlight = requestsInFlight(page);
  const further = furtherPages(page);
  await page.goto(GRID_URL);
  const count = await expectLoadedAhead(page, further);
  // The session ends (as when it expires): the server answers the
  // request for the next page with a redirect to the login page, which
  // has no pictures, as the last page has none after it.
  //
  // Each reply of the server renews the session cookie, so a reply that
  // arrives after the cookies are cleared (a picture's, the rescan
  // status') brings the session back: the next page then loads, and
  // nothing fails. So nothing may be under way when they are cleared.
  await expect(page.locator('#rescan-status')).toHaveAttribute(
    'data-active',
    'false',
  );
  await expect.poll(() => inFlight.size).toBe(0);
  await context.clearCookies();
  // The browser's error for the request, and the script's.
  consoleErrors.allow(/Failed to load resource/);
  consoleErrors.allow(/Failed to load more images/);
  await page.mouse.wheel(0, 100_000);
  await expect(
    page.locator('.page-load-status .infinite-scroll-error'),
  ).toBeVisible();
  await expect(
    page.locator('.page-load-status .infinite-scroll-last'),
  ).toBeHidden();
  await expect(items(page)).toHaveCount(count);
  // Nothing more is asked for, until the page is loaded again.
  const asked = further.length;
  await page.mouse.wheel(0, -500);
  await page.mouse.wheel(0, 500);
  await page.waitForLoadState('networkidle');
  expect(further.length).toBe(asked);
});

/** Where the page is: its address, and what is at the top of the window. */
const place = (page: Page) =>
  page.evaluate(() => {
    const first = [...document.querySelectorAll('.grid-item')].find(
      (item) => item.getBoundingClientRect().bottom > 0,
    )!;
    return {
      address: location.href,
      scrollY: Math.round(scrollY),
      picture: first.querySelector('img')!.alt,
      top: Math.round(first.getBoundingClientRect().top),
    };
  });

test('a reload, or coming back, shows the same place', async ({ page }) => {
  await page.goto(GRID_URL);
  // To the start of the fourth page, which gets loaded on the way.
  const fourth = items(page).nth(3 * PAGE_SIZE);
  await expect(async () => {
    await page.mouse.wheel(0, 1000);
    await expect(fourth).toBeAttached({ timeout: 300 });
  }).toPass();
  await fourth.scrollIntoViewIfNeeded();
  await expect(page).toHaveURL(/\/search\/images\/grid\/3\b/);
  await page.waitForLoadState('networkidle');
  const before = await place(page);
  expect(before.scrollY).toBeGreaterThan(page.viewportSize()!.height);
  // Leaving the page and coming back: the document has all the pages
  // up to the one in the address (not that page alone, which is what
  // the script got from the same address), so the browser can go back
  // to where it was.
  await page.goto('/about');
  await page.goBack();
  await expect.poll(() => place(page)).toEqual(before);
  // The same for a reload; the script then asks for the pages after.
  const further = furtherPages(page);
  await page.reload();
  await expect.poll(() => place(page)).toEqual(before);
  await page.waitForLoadState('networkidle');
  expect(further[0]).toBe(4);
  expect(await place(page)).toEqual(before);
  // The address follows the pages added to such a document,
  await items(page)
    .nth(4 * PAGE_SIZE)
    .scrollIntoViewIfNeeded();
  await expect(page).toHaveURL(/\/search\/images\/grid\/4\b/);
  // and the ones above, which are there.
  await page.evaluate(() => scrollTo(0, 0));
  await expect(page).toHaveURL(/\/search\/images\/grid\/0\b/);
  expect((await place(page)).picture).toBe(
    await items(page).first().locator('img').getAttribute('alt'),
  );
});

test('a picture opened right after scrolling keeps the place', async ({
  page,
}) => {
  await page.goto(GRID_URL);
  // The fourth page gets loaded, then back to the top.
  const fourth = items(page).nth(3 * PAGE_SIZE);
  await expect(async () => {
    await page.mouse.wheel(0, 1000);
    await expect(fourth).toBeAttached({ timeout: 300 });
  }).toPass();
  await page.evaluate(() => scrollTo({ top: 0, behavior: 'instant' }));
  await expect(page).toHaveURL(/\/search\/images\/grid\/0\b/);
  await page.waitForLoadState('networkidle');
  // The picture's page is held back until the evaluate below has
  // returned where the page was: the page it runs in goes away once the
  // picture's page arrives, and with it, what the evaluate returns.
  let release = () => {};
  const held = new Promise<void>((resolve) => (release = resolve));
  await page.route(
    (url) => url.pathname.startsWith('/view/'),
    async (route) => {
      await held;
      await route.continue();
    },
  );
  // To the fourth page, and a click on its first picture within the
  // same frame as the scrolling is seen: before the address follows on
  // its own.
  const before = await fourth.evaluate(async (item) => {
    // At once (the page's scrolling is smooth otherwise); the script
    // is told with the next frame.
    item.scrollIntoView({ behavior: 'instant' });
    await new Promise((resolve) => requestAnimationFrame(resolve));
    const place = {
      scrollY: Math.round(scrollY),
      top: Math.round(item.getBoundingClientRect().top),
    };
    (item as HTMLElement).click();
    return place;
  });
  release();
  expect(before.scrollY).toBeGreaterThan(page.viewportSize()!.height);
  await expect(page).not.toHaveURL(/\/search\/images\/grid\//);
  await page.goBack();
  await expect(page).toHaveURL(/\/search\/images\/grid\/3\b/);
  await expect
    .poll(() =>
      fourth.evaluate((item) => ({
        scrollY: Math.round(scrollY),
        top: Math.round(item.getBoundingClientRect().top),
      })),
    )
    .toEqual(before);
});
