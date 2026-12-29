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

// Smoke test: every page of the application loads for a logged in
// user, with a success status, its navigation bar, and no console
// errors (checked by the fixture); and the navigation bar keeps its
// items on one line.

import { test, expect, FOLDER_URL, type Page } from './fixtures';

const FOLDER = FOLDER_URL.replace('/folder/', '');

const PAGES = [
  '/',
  '/about',
  '/curate',
  '/curate/flagged-images',
  '/curate/events',
  '/search/folders/list',
  '/search/folders/covers',
  '/search/folders/by-year/2021',
  '/search/folders/no-year',
  '/search/images/list',
  '/search/images/grid/0',
  '/search/help',
  `${FOLDER_URL}`,
  `${FOLDER_URL}/list`,
  `${FOLDER_URL}/details`,
  `${FOLDER_URL}/images/IMG_0001`,
  `${FOLDER_URL}/image-metadata/IMG_0001`,
  `${FOLDER_URL}/image-record/IMG_0001`,
  `/view/${FOLDER}/IMG_0001`,
  '/settings',
  '/status',
  '/status/errors',
  '/stats/lenses',
  '/stats/cameras',
  ...[
    'countries',
    'cities',
    'people',
    'keywords',
    'years',
    'months',
    'dates',
    'days-of-the-year',
    'cameras',
    'lenses',
    'f-stops',
    'iso',
    'focal-length',
    'shapes',
    'aspect-ratios',
    'roles',
  ].map((s) => `/list/${s}`),
];

/** Loads the page, and checks the status, location and navigation bar. */
async function loads(page: Page, url: string): Promise<void> {
  const resp = await page.goto(url, { waitUntil: 'networkidle' });
  expect(resp?.status(), 'status').toBe(200);
  // The login page has a navigation bar too, so check that we were not
  // sent there.
  expect(new URL(page.url()).pathname).not.toMatch(/^\/auth\//);
  await expect(page.locator('nav.navbar')).toBeVisible();
  // The page's bundle has set up the suggestions of the search box
  // (see js/suggest.ts).
  await expect(page.locator('nav #entry')).toHaveAttribute('role', 'combobox');
}

for (const url of PAGES) {
  test(`${url} loads`, async ({ page }) => {
    await loads(page, url);
  });
}

// These redirect to the first matching image or result. A search shows
// folders when it is only about the folder as a whole (a place), and
// pictures when it says something about the picture (a person).
for (const [url, to] of [
  ['/search/images/view', /^\/view\//],
  ['/search?q=country:Japan', /^\/search\/folders\//],
  ['/search?q=person:Alice', /^\/search\/images\/grid\//],
  ['/search?q=Zurich', /^\/search\/folders\//],
  ['/search?q=Alice', /^\/search\/images\/grid\//],
] as const) {
  test(`${url} redirects and loads`, async ({ page }) => {
    await loads(page, url);
    expect(new URL(page.url()).pathname).toMatch(to);
  });
}

for (const [list, prefix] of [
  ['/stats/lenses', '/stats/lens/'],
  ['/stats/cameras', '/stats/camera/'],
]) {
  test(`the first ${prefix} page loads`, async ({ page }) => {
    await page.goto(list);
    const href = await page
      .locator(`a[href*="${prefix}"]`)
      .first()
      .getAttribute('href');
    expect(href).toBeTruthy();
    await loads(page, href!);
  });
}

// The navigation bar's items on the right (the rescan button, and the
// links and buttons after it) stay on one line, in order, from phones
// (where some are hidden) to wide screens (where they have labels).
for (const width of [375, 600, 900, 1280, 1920]) {
  test(`the navigation bar's items stay on one line at ${width}px`, async ({
    page,
  }) => {
    await page.setViewportSize({ width, height: 800 });
    await loads(page, '/');
    // From 576px up, the idle rescan button shows, and is among them.
    if (width >= 576) {
      await expect(
        page.locator('#rescan-status button[form=rescan-form]'),
      ).toBeVisible();
    }
    const items = page.locator(
      '#nav .navbar-nav:not(#nav-breadcrumbs) :is(.nav-link, .btn):visible',
    );
    const boxes = await items.evaluateAll((els) =>
      els.map((el) => {
        const r = el.getBoundingClientRect();
        return { left: r.left, right: r.right, middle: (r.top + r.bottom) / 2 };
      }),
    );
    // At least the status link and an item after it (the idle rescan
    // button is hidden on phones).
    expect(boxes.length, 'items').toBeGreaterThanOrEqual(2);
    for (let i = 1; i < boxes.length; i++) {
      const [prev, cur] = [boxes[i - 1], boxes[i]];
      expect(Math.abs(cur.middle - prev.middle), `item ${i} line`).toBeLessThan(
        2,
      );
      expect(cur.left, `item ${i} after the previous`).toBeGreaterThanOrEqual(
        prev.right - 1,
      );
    }
  });
}
