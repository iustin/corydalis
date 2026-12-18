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

// The two views of the folders (covers and list) on the real pages:
// their layout, their filters (js/folders.ts) and the view remembered.
// The filters' rules are unit tested (js/folders*.test.ts), and what
// the server sends for a year of many folders in the handlers' tests;
// these check that the pages, the scripts and the style sheet work
// together. The counts depend on the library made by setup.sh: 20
// folders of 6 pictures over four years, two of them events.

import {
  test,
  expect,
  dataRows,
  gotoTable,
  groups,
  type Page,
} from './fixtures';

const COVERS = '/search/folders/covers';
const LIST = '/search/folders/list';
const T = '#folderlist';

/** The covers shown (not the hidden ones). */
const tiles = (page: Page) => page.locator('.folder-tile:visible');

const status = (page: Page) => page.locator('#folder-filter-status');

/** The names of the folders listed, in order. */
const names = async (page: Page) => (await dataRows(page, T)).map((r) => r[1]);

test.describe('covers view', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto(COVERS);
  });

  test('shows the folders by year and month, with their covers', async ({
    page,
  }) => {
    await expect(page.locator('.toolbar .nav-link.active')).toHaveText(
      'Covers',
    );
    await expect(page.locator('.summary')).toContainText('20 folders');
    await expect(page.locator('.summary')).toContainText('2 events');
    // The files declaring the events are not untracked files to warn
    // about.
    await expect(page.locator('.summary .badge')).toHaveCount(0);
    await expect(page.locator('.year-group')).toHaveCount(4);
    await expect(page.locator('.year-group .group-head').first()).toContainText(
      '2021',
    );
    await expect(tiles(page)).toHaveCount(20);
    // A name is shown without its date, which is below it.
    const first = tiles(page).first();
    await expect(first.locator('.tile-name')).toHaveText('Zurich trip 0');
    await expect(first.locator('.tile-info')).toContainText('January 1');
    // Only the picture and the name lead to the folder; the number of
    // pictures says what it counts when pointed at.
    await expect(first.locator('.tile-info')).not.toHaveCSS(
      'cursor',
      'pointer',
    );
    await expect(first.locator('a .tile-info')).toHaveCount(0);
    const count = first.locator('.tile-count');
    // Its folder has a movie (see e2e/run.sh).
    await expect(count).toHaveAttribute('title', '5 pictures, 1 movie');
    await expect(
      count.locator(':scope > [aria-hidden="true"]:not(.fa-images)'),
    ).toHaveText('6');
    await expect(count.locator('xpath=ancestor::a')).toHaveCount(0);
    await first.locator('.tile-name').click();
    await expect(page).toHaveURL(/\/folder\//);
    await page.goBack();
    // The covers are next to their month, in a row.
    const label = await page.locator('.month-label').first().boundingBox();
    const cover = await first.boundingBox();
    expect(label && cover && label.x + label.width <= cover.x).toBe(true);
    // The first cover's picture loads.
    await expect
      .poll(() =>
        first
          .locator('img')
          .evaluate((img) => (img as HTMLImageElement).naturalWidth),
      )
      .toBeGreaterThan(0);
  });

  test('filters the folders by name, as one set of covers', async ({
    page,
  }) => {
    const box = page.locator('#folder-filter');
    await expect(status(page)).toBeHidden();
    // The case and the accents don't matter.
    await box.fill('KYŌTO');
    await expect(tiles(page)).toHaveCount(4);
    await expect(status(page)).toContainText('4 of 20 folders · 24 pictures');
    await expect(page.locator('.group-head:visible')).toHaveCount(0);
    await expect(page.locator('.month-label:visible')).toHaveCount(0);
    // Without the groups, a cover says its year.
    await expect(tiles(page).first().locator('.tile-info')).toContainText(
      /\w+ \d+, 20\d\d/,
    );
    // The covers are in one set of rows: the first two side by side.
    const [a, b] = [
      await tiles(page).nth(0).boundingBox(),
      await tiles(page).nth(1).boundingBox(),
    ];
    expect(a && b && a.y === b.y && b.x > a.x).toBe(true);
    await expect(page.locator('.jump-toggle')).toBeDisabled();

    await box.fill('kyoto 2023');
    await expect(tiles(page)).toHaveCount(1);
    await box.fill('no such folder');
    await expect(tiles(page)).toHaveCount(0);
    await expect(status(page)).toContainText('No match among 20 folders');

    await status(page).getByRole('button', { name: 'Clear' }).click();
    await expect(box).toHaveValue('');
    await expect(status(page)).toBeHidden();
    await expect(tiles(page)).toHaveCount(20);
    await expect(page.locator('.group-head:visible')).toHaveCount(4);
    await expect(page.locator('.jump-toggle')).toBeEnabled();
  });

  test('filters the folders by kind', async ({ page }) => {
    const chip = (kind: string) =>
      page.locator(`.kind-chips button[data-kind=${kind}]`);
    await expect(page.locator('.kind-chips button')).toHaveText([
      /Getaways\s*1/,
      /Birthdays\s*1/,
      /Day-to-day\s*18/,
    ]);
    await chip('getaway').click();
    await expect(chip('getaway')).toHaveAttribute('aria-pressed', 'true');
    await expect(tiles(page)).toHaveCount(1);
    await expect(tiles(page).locator('.tile-name')).toHaveText('Kyoto trip 2');
    await expect(status(page)).toContainText('1 of 20 folders · 6 pictures');
    // Several kinds show the folders of any of them.
    await chip('birthday').click();
    await expect(tiles(page)).toHaveCount(2);
    // With a name, both must match.
    await page.locator('#folder-filter').fill('zurich');
    await expect(tiles(page)).toHaveCount(1);
    await expect(tiles(page).locator('.tile-name')).toHaveText('Zurich trip 5');
    await chip('getaway').click();
    await chip('birthday').click();
    await expect(tiles(page)).toHaveCount(4);
    await expect(chip('birthday')).toHaveAttribute('aria-pressed', 'false');
  });

  test('jumps to a year', async ({ page }) => {
    await page.setViewportSize({ width: 1280, height: 400 });
    await page.locator('.jump-toggle').click();
    await page.locator('.jump-menu a', { hasText: '2024' }).click();
    await expect(page).toHaveURL(/#y2024$/);
    await expect(page.locator('#y2024 .group-head')).toBeInViewport();
  });

  test('keeps the search in the links of its covers and tabs', async ({
    page,
  }) => {
    await page.goto(`${COVERS}?q=year:2022`);
    await expect(tiles(page)).toHaveCount(5);
    await expect(tiles(page).first().locator('.tile-link')).toHaveAttribute(
      'href',
      /\?q=year%3A2022$/,
    );
    await page.locator('.toolbar .nav-link', { hasText: 'List' }).click();
    await expect(page).toHaveURL(/\/search\/folders\/list\?q=year%3A2022$/);
    await expect(page.locator(`${T} tbody tr:not(.group-header)`)).toHaveCount(
      5,
    );
  });

  test('shows two covers per row on a phone, the month above them', async ({
    page,
  }) => {
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(`${COVERS}?q=year:2021`);
    const label = await page.locator('.month-label').first().boundingBox();
    const cover = await tiles(page).first().boundingBox();
    expect(label && cover && label.y + label.height <= cover.y).toBe(true);
    expect(cover && cover.width > 150 && cover.width < 195).toBe(true);
    // Nothing is wider than the window.
    expect(
      await page.evaluate(
        () => document.documentElement.scrollWidth <= window.innerWidth,
      ),
    ).toBe(true);
  });
});

test.describe('list view', () => {
  test.beforeEach(async ({ page }) => {
    await gotoTable(page, LIST, T);
  });

  test('lists the folders with their kind, the day-to-day ones as lesser rows', async ({
    page,
  }) => {
    await expect(page.locator('.toolbar .nav-link.active')).toHaveText('List');
    const rows = await dataRows(page, T);
    expect(rows).toHaveLength(20);
    // Cover, name (without the date), date, pictures, kind, places.
    expect(rows[0].slice(1, 7)).toEqual([
      'Zurich trip 0',
      '2021-01-01',
      '6',
      'Day-to-day',
      'Switzerland',
      'Zurich',
    ]);
    await expect(page.locator(`${T} tbody tr.minor`)).toHaveCount(18);
    const event = page.locator(`${T} tbody tr[data-kind=getaway]`);
    await expect(event).not.toHaveClass(/minor/);
    await expect(event.locator('td').nth(4)).toHaveText('Getaway');
  });

  test('switches between the events and all the folders', async ({ page }) => {
    const button = (show: string) =>
      page.locator(`.events-switch button[data-show=${show}]`);
    // The folders are few, so all are listed at first.
    await expect(button('all')).toHaveAttribute('aria-pressed', 'true');
    await button('events').click();
    await expect(button('events')).toHaveAttribute('aria-pressed', 'true');
    await expect(button('all')).toHaveAttribute('aria-pressed', 'false');
    expect(await names(page)).toEqual(['Zurich trip 5', 'Kyoto trip 2']);
    expect(await groups(page, T)).toEqual(['Feb 2022 (1)', 'Nov 2023 (1)']);
    await button('all').click();
    expect(await names(page)).toHaveLength(20);
  });

  test('filters the folders listed by name, and offers the others', async ({
    page,
  }) => {
    const box = page.locator('#folder-filter');
    await box.fill('zürich');
    expect(await names(page)).toHaveLength(4);
    await expect(status(page)).toContainText('4 of 20 folders · 24 pictures');
    await expect(status(page).locator('.filter-more')).toBeHidden();

    await page.locator('.events-switch button[data-show=events]').click();
    expect(await names(page)).toEqual(['Zurich trip 5']);
    await expect(status(page)).toContainText('1 of 2 events · 6 pictures');
    await expect(status(page).locator('.filter-more')).toContainText(
      '3 folders more among the day-to-day ones',
    );
    await status(page).getByRole('button', { name: 'Show all' }).click();
    expect(await names(page)).toHaveLength(4);
    await expect(
      page.locator('.events-switch button[data-show=all]'),
    ).toHaveAttribute('aria-pressed', 'true');

    // The filter works with those of the columns.
    await page.locator(`${T} .filter-row td:nth-child(3) input`).fill('2021');
    await expect(page.locator(`${T} tbody tr:not(.group-header)`)).toHaveCount(
      1,
    );
    await expect(status(page)).toContainText('1 of 20 folders · 6 pictures');
    await status(page).getByRole('button', { name: 'Clear' }).click();
    await expect(page.locator(`${T} tbody tr:not(.group-header)`)).toHaveCount(
      5,
    );
  });

  test('jumps to a year, by the menu and by the address', async ({ page }) => {
    await page.setViewportSize({ width: 1280, height: 400 });
    const header = (label: string) =>
      page.locator(`${T} tr.group-header`, { hasText: label });
    await expect(header('Apr 2024')).not.toBeInViewport();
    await page.locator('.jump-toggle').click();
    await page.locator('.jump-menu a', { hasText: '2024' }).click();
    await expect(header('Apr 2024')).toBeInViewport();

    // An address naming a group, in the page and from another one.
    await page.goto(`${LIST}#m2023-11`);
    await expect(header('Nov 2023')).toBeInViewport();
    await page.goto('/about');
    await gotoTable(page, `${LIST}#m2022-02`, T);
    await expect(header('Feb 2022')).toBeInViewport();
  });

  test('shows a row as the cover, the name with its details, and the number on a phone', async ({
    page,
  }) => {
    await page.setViewportSize({ width: 390, height: 844 });
    await gotoTable(page, LIST, T);
    const row = page.locator(`${T} tbody tr[data-kind=getaway]`);
    await expect(row.locator('td:visible')).toHaveCount(3);
    await expect(row.locator('.sub:visible')).toContainText('2023-11-15');
    await expect(page.locator(`${T} .filter-row`)).toBeHidden();
    await expect(page.locator('#folder-filter')).toBeVisible();
    expect(
      await page.evaluate(
        () => document.documentElement.scrollWidth <= window.innerWidth,
      ),
    ).toBe(true);
  });
});

test.describe('the view remembered', () => {
  // The tests change the browser's cookie, so each has its own state.
  test('searches for folders show the view used last', async ({ page }) => {
    await page.goto(COVERS);
    await page.goto('/search/folders/by-year/2021');
    await expect(page).toHaveURL(/\/search\/folders\/covers\?q=year%3A2021$/);
    await expect(tiles(page)).toHaveCount(5);

    await page.locator('.toolbar .nav-link', { hasText: 'List' }).click();
    await expect(page).toHaveURL(/\/search\/folders\/list\?q=year%3A2021$/);
    await page.goto('/search/folders/by-year/2022');
    await expect(page).toHaveURL(/\/search\/folders\/list\?q=year%3A2022$/);
  });
});
