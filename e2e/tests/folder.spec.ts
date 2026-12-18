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

// A folder's page (Handler.Folder), in a browser: its three views, the
// menu of the sub-folders (js/folder.ts makes it work in the list), the
// slideshow and the view remembered. What the server sends is checked
// in the handlers' tests, and the script's rules in js/folder.test.ts;
// these check that the pages, the scripts and the style sheet work
// together. They depend on the library made by setup.sh: folders of 6
// pictures, one of which ("2023-03-17 Zurich trip 10") has two of them
// in each of two sub-folders.

import {
  test,
  expect,
  dataRows,
  gotoTable,
  groups,
  FOLDER,
  FOLDER_URL,
  type Page,
} from './fixtures';

/** The folder with sub-folders. */
const SUBS = '2023-03-17 Zurich trip 10';
const SUBS_URL = `/folder/${encodeURIComponent(SUBS)}`;
const I = '#imagelist';

const tab = (page: Page, label: string) =>
  page.locator('.toolbar .nav-link', { hasText: label });

/** Uses an item of the menu of the sub-folders. */
async function jumpTo(page: Page, label: string): Promise<void> {
  await page.locator('.jump-toggle').click();
  await page.locator('.jump-menu a', { hasText: label }).click();
}

const fitsWindow = (page: Page) =>
  page.evaluate(
    () => document.documentElement.scrollWidth <= window.innerWidth,
  );

test.describe('grid view', () => {
  test('shows the pictures sub-folder by sub-folder', async ({ page }) => {
    await page.goto(SUBS_URL);
    await expect(page.locator('.page-head h1')).toHaveText(SUBS);
    await expect(tab(page, 'Grid')).toHaveClass(/active/);
    const summary = page.locator('.summary');
    await expect(summary).toContainText('Friday, March 17, 2023');
    await expect(summary).toContainText('6 pictures');
    await expect(summary).toContainText('2 sub-folders');
    await expect(summary.locator('a', { hasText: 'Zurich' })).toHaveAttribute(
      'href',
      /\/search\?q=city%3DZurich$/,
    );
    await expect(summary.locator('.badge')).toHaveCount(0);

    // The folder's own pictures, then the sub-folders by name (not in
    // the order of their pictures' dates, which is the other way round).
    await expect(page.locator('#folder-grid .group-name')).toHaveText([
      'Top level',
      'evening',
      'walk',
    ]);
    const sections = page.locator('#folder-grid section');
    await expect(sections).toHaveCount(3);
    for (const n of [0, 1, 2]) {
      await expect(sections.nth(n).locator('.grid-item')).toHaveCount(2);
    }
    await expect(sections.nth(1).locator('.group-meta')).toHaveText(
      'Friday, March 17 · Zurich · 2 pictures',
    );

    // The pictures of a sub-folder are in a row, below its header, and
    // they load.
    const head = await sections.nth(0).locator('.group-head').boundingBox();
    const items = sections.nth(0).locator('.grid-item');
    const first = await items.nth(0).boundingBox();
    const second = await items.nth(1).boundingBox();
    expect(head && first && head.y + head.height <= first.y + 1).toBe(true);
    expect(first && second && first.y === second.y).toBe(true);
    expect(first && second && first.x + first.width <= second.x).toBe(true);
    await expect
      .poll(() =>
        items
          .nth(0)
          .locator('img')
          .evaluate((img) => (img as HTMLImageElement).naturalWidth),
      )
      .toBeGreaterThan(0);
  });

  test('has no headers and no menu for a folder without sub-folders', async ({
    page,
  }) => {
    await page.goto(FOLDER_URL);
    await expect(page.locator('#folder-grid .grid-item')).toHaveCount(6);
    await expect(page.locator('.group-head')).toHaveCount(0);
    await expect(page.locator('.jump-toggle')).toHaveCount(0);
    await expect(page.locator('.summary')).not.toContainText('sub-folder');
  });

  test('jumps to a sub-folder', async ({ page }) => {
    await page.setViewportSize({ width: 1280, height: 400 });
    await page.goto(SUBS_URL);
    const walk = page.locator('#folder-grid section', {
      has: page.locator('.group-name', { hasText: 'walk' }),
    });
    await expect(walk.locator('.group-head')).not.toBeInViewport();
    await jumpTo(page, 'walk');
    await expect(walk.locator('.group-head')).toBeInViewport();
    await expect(page).toHaveURL(/#sub-3$/);
  });

  test('starts the slideshow at the first picture', async ({ page }) => {
    await page.goto(SUBS_URL);
    await page.locator('a.slideshow').click();
    await expect(page).toHaveURL(
      new RegExp(`/view/${encodeURIComponent(SUBS)}/IMG_0061(\\?.*)?$`),
    );
  });

  test('opens a picture in the viewer', async ({ page }) => {
    await page.goto(SUBS_URL);
    await page
      .locator('#folder-grid section')
      .nth(2)
      .locator('a')
      .first()
      .click();
    await expect(page).toHaveURL(
      new RegExp(`/view/${encodeURIComponent(SUBS)}/walk/IMG_0063(\\?.*)?$`),
    );
  });

  test('shows one picture per row on a phone', async ({ page }) => {
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(SUBS_URL);
    const items = page
      .locator('#folder-grid section')
      .nth(0)
      .locator('.grid-item');
    const first = await items.nth(0).boundingBox();
    const second = await items.nth(1).boundingBox();
    expect(first && second && first.y + first.height <= second.y).toBe(true);
    // The tools are below the tabs, the slideshow as its icon alone.
    await expect(page.locator('a.slideshow')).toBeVisible();
    await expect(page.locator('a.slideshow span:visible')).toHaveCount(1);
    expect(await fitsWindow(page)).toBe(true);
  });
});

test.describe('list view', () => {
  test('lists the pictures, grouped by sub-folder', async ({ page }) => {
    await page.goto(SUBS_URL);
    await tab(page, 'List').click();
    await expect(page).toHaveURL(
      new RegExp(`${encodeURIComponent(SUBS)}/list$`),
    );
    await expect(tab(page, 'List')).toHaveClass(/active/);
    await expect(page.locator(`${I} thead .sort-button`).first()).toBeVisible();
    const rows = await dataRows(page, I);
    expect(rows).toHaveLength(6);
    // By sub-folder, in the grid's order (by name), then by date.
    expect(await groups(page, I)).toEqual([
      'Top level (2)',
      'evening (2)',
      'walk (2)',
    ]);
    expect(rows.map((r) => r[1].split('\n')[0])).toEqual([
      'IMG_0061',
      'IMG_0062',
      'IMG_0065',
      'IMG_0066',
      'IMG_0063',
      'IMG_0064',
    ]);
    // A row: when and how the picture was taken.
    const row = page.locator(`${I} tbody tr`, { hasText: 'IMG_0063' });
    await expect(row).toContainText('2023-03-17 11:15:00');
    await expect(row).toContainText('1/250s');
    await expect(row.locator('td').nth(2)).toHaveText('walk');
    // The name leads to the image's page.
    await expect(row.locator('a', { hasText: 'IMG_0063' })).toHaveAttribute(
      'href',
      new RegExp(`${encodeURIComponent(SUBS)}/images/walk/IMG_0063$`),
    );
  });

  test('has no sub-folders column without sub-folders', async ({ page }) => {
    await gotoTable(page, `${FOLDER_URL}/list`, I);
    await expect(page.locator(`${I} thead tr`).first()).not.toContainText(
      'Sub-folder',
    );
    expect(await groups(page, I)).toEqual([]);
    expect(await dataRows(page, I)).toHaveLength(6);
  });

  test('jumps to a sub-folder, by the menu and by the address', async ({
    page,
  }) => {
    await page.setViewportSize({ width: 1280, height: 400 });
    await gotoTable(page, `${SUBS_URL}/list`, I);
    const header = (label: string) =>
      page.locator(`${I} tr.group-header`, { hasText: label });
    await expect(header('walk')).not.toBeInViewport();
    await jumpTo(page, 'walk');
    await expect(header('walk')).toBeInViewport();

    // By the address: the page loaded without it doesn't show the
    // sub-folder, as checked above.
    await page.goto('/about');
    await gotoTable(page, `${SUBS_URL}/list#sub-3`, I);
    await expect(header('walk')).toBeInViewport();
  });

  test('shows a row as the picture, the name with its details, and the time on a phone', async ({
    page,
  }) => {
    await page.setViewportSize({ width: 390, height: 844 });
    await gotoTable(page, `${SUBS_URL}/list`, I);
    const row = page.locator(`${I} tbody tr`, { hasText: 'IMG_0063' });
    await expect(row.locator('td:visible')).toHaveCount(3);
    await expect(row.locator('.sub:visible')).toContainText('March 17, 2023');
    await expect(row.locator('td:visible').nth(2)).toHaveText('11:15:00', {
      useInnerText: true,
    });
    await expect(page.locator(`${I} .filter-row`)).toBeHidden();
    expect(await fitsWindow(page)).toBe(true);
  });
});

test.describe('details view', () => {
  test('shows what is known about the folder', async ({ page }) => {
    await page.goto(SUBS_URL);
    await tab(page, 'Details').click();
    await expect(page).toHaveURL(
      new RegExp(`${encodeURIComponent(SUBS)}/details$`),
    );
    await expect(tab(page, 'Details')).toHaveClass(/active/);
    await expect(
      page.locator('.card-header', { hasText: 'Folder storage' }),
    ).toBeVisible();
    await expect(page.locator('.card', { hasText: 'Camera(s)' })).toContainText(
      'X-T5',
    );
    await expect(page.locator('#folder-grid')).toHaveCount(0);
    await expect(page.locator(I)).toHaveCount(0);
  });
});

test.describe('the view remembered', () => {
  // The tests change the browser's cookie, so each has its own state.
  const tile = (page: Page) =>
    page
      .locator('.folder-tile', { hasText: 'Zurich trip 0' })
      .locator('.tile-link');

  test('links to a folder lead to the view used last', async ({ page }) => {
    await page.goto('/search/folders/covers');
    await expect(tile(page)).toHaveAttribute(
      'href',
      new RegExp(`${encodeURIComponent(FOLDER)}\\?`),
    );

    await page.goto(`${SUBS_URL}/list`);
    await page.goto('/search/folders/covers');
    await expect(tile(page)).toHaveAttribute(
      'href',
      new RegExp(`${encodeURIComponent(FOLDER)}/list\\?`),
    );
    await tile(page).click();
    await expect(tab(page, 'List')).toHaveClass(/active/);

    // The neighbours of a folder open in the view shown.
    await page.locator('.page-head a').last().click();
    await expect(tab(page, 'List')).toHaveClass(/active/);
    await expect(page.locator('.page-head h1')).not.toHaveText(FOLDER);

    await tab(page, 'Grid').click();
    await page.goto('/search/folders/covers');
    await expect(tile(page)).toHaveAttribute(
      'href',
      new RegExp(`${encodeURIComponent(FOLDER)}\\?`),
    );
  });
});
