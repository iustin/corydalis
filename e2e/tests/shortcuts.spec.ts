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

// The keyboard shortcuts outside the viewer (js/shortcuts.ts), and the
// ways into and out of it: the keys follow the links that the server
// writes into the pages for them (src/Handler/PageKeys.hs), each bundle
// handles them, and a real browser moves the focus. The viewer's other
// keys are in viewer.spec.ts.

import { test, expect, FOLDER, FOLDER_URL, type Page } from './fixtures';

const Q = '?q=person%3DAlice';

/** Presses a key, and waits for the page that it leads to. */
async function keyLeadsTo(page: Page, key: string, address: RegExp) {
  await Promise.all([page.waitForURL(address), page.keyboard.press(key)]);
}

/** Checks that the page kept the search. */
function keepsSearch(page: Page) {
  expect(new URL(page.url()).searchParams.get('q')).toBe('person=Alice');
}

test('the keys go around the views of a search', async ({ page }) => {
  await page.goto(`/search/images/list${Q}`);
  await keyLeadsTo(page, 'b', /\/search\/images\/grid\/0/);
  keepsSearch(page);
  await keyLeadsTo(page, 'd', /\/search\/folders\//);
  keepsSearch(page);
  await keyLeadsTo(page, 'v', /\/view\//);
  keepsSearch(page);
  await keyLeadsTo(page, 'l', /\/search\/images\/list/);
  keepsSearch(page);
});

test('the keys go between a picture, its page and its folder', async ({
  page,
}) => {
  const folder = (view: string) => (u: URL) =>
    decodeURIComponent(u.pathname) === `/folder/${FOLDER}${view}`;
  await page.goto(`${FOLDER_URL}/images/IMG_0002${Q}`);
  await keyLeadsTo(page, 'v', /\/view\/.*\/IMG_0002/);
  await page.keyboard.press('L');
  await page.waitForURL(folder('/list'));
  await page.keyboard.press('B');
  await page.waitForURL(folder(''));
  keepsSearch(page);
  await keyLeadsTo(page, 'u', /\/search\/folders\//);
  keepsSearch(page);
});

test('h goes home, from a page and from the viewer', async ({ page }) => {
  const home = (u: URL) => u.pathname === '/';
  for (const path of ['/search/images/grid/0', '/stats/cameras']) {
    await page.goto(path);
    await page.keyboard.press('h');
    await page.waitForURL(home);
  }
  await page.goto('/search/images/list');
  await keyLeadsTo(page, 'v', /\/view\//);
  await page.keyboard.press('h');
  await page.waitForURL(home);
});

test('the keys of the home page', async ({ page }) => {
  for (const [key, address] of [
    ['v', /\/view\//],
    ['b', /\/search\/images\/grid\/0/],
    ['l', /\/search\/images\/list/],
    ['d', /\/search\/folders\//],
    ['r', /\/view\//],
    ['t', /\?q=on(%3A|:)/],
  ] as const) {
    await page.goto('/');
    await keyLeadsTo(page, key, address);
  }
});

test('a and A flag the picture of its page', async ({ page }) => {
  await page.goto(`${FOLDER_URL}/images/IMG_0003`);
  for (const [key, method] of [
    ['a', 'PUT'],
    ['A', 'DELETE'],
  ]) {
    const [reply] = await Promise.all([
      page.waitForResponse((r) => r.url().includes('/image/flag/')),
      page.keyboard.press(key),
    ]);
    expect(reply.request().method()).toBe(method);
    expect(reply.ok()).toBe(true);
  }
});

test('a search that finds only folders says so', async ({ page }) => {
  const address = '/search/folders/list?q=is%3Avacation';
  await page.goto(address);
  await page.keyboard.press('b');
  await expect(page.locator('.toast-body')).toHaveText(
    "This search can't find pictures, only folders",
  );
  expect(page.url()).toContain(address);
});

// One page for each bundle: basic, grid, plots.
for (const path of ['/about', '/search/images/grid/0', '/stats/cameras']) {
  test(`/ and ? work on ${path}`, async ({ page }) => {
    await page.goto(path);
    const entry = page.locator('nav #entry');
    await page.keyboard.press('/');
    await expect(entry).toBeFocused();
    await expect(entry).toHaveValue('');
    // They are text there.
    await page.keyboard.type('/?b');
    await expect(entry).toHaveValue('/?b');
    await page.keyboard.press('Escape');
    if (await entry.evaluate((box) => box === document.activeElement)) {
      // The first one closed the suggestions.
      await page.keyboard.press('Escape');
    }
    await expect(entry).not.toBeFocused();

    const help = page.getByRole('dialog', { name: 'Keyboard shortcuts' });
    await page.keyboard.press('?');
    await expect(help).toBeVisible();
    await expect(help).toContainText('Go to the search box');
    await page.keyboard.press('/');
    await expect(help).toBeHidden();
    // That key did nothing else.
    await expect(entry).not.toBeFocused();
    // The other ways to close it, which the page's script must have.
    for (const close of [
      () => page.keyboard.press('Escape'),
      () => help.getByRole('button', { name: 'Close' }).click(),
      () => page.mouse.click(5, 5),
    ]) {
      await page.keyboard.press('?');
      await expect(help).toBeVisible();
      await close();
      await expect(help).toBeHidden();
    }
    expect(new URL(page.url()).pathname).toBe(path);
  });
}

test('/ replaces the search, and an arrow key keeps it', async ({ page }) => {
  await page.goto(`/search/images/list${Q}`);
  const entry = page.locator('nav #entry');
  await expect(entry).toHaveValue('person=Alice');
  await page.keyboard.press('/');
  await page.keyboard.press('ArrowRight');
  await page.keyboard.type(' 2022');
  await expect(entry).toHaveValue('person=Alice 2022');
  await entry.blur();
  await page.keyboard.press('/');
  await page.keyboard.type('rome');
  await expect(entry).toHaveValue('rome');
});

test('Escape leaves the box of a search to correct', async ({
  page,
  consoleErrors,
}) => {
  consoleErrors.allow(/status of 400/);
  await page.goto('/search?q=countri%3Aitaly');
  const again = page.locator('#search-again');
  await expect(again).toBeFocused();
  await page.keyboard.press('Escape');
  await expect(again).not.toBeFocused();
  await page.keyboard.press('?');
  await expect(
    page.getByRole('dialog', { name: 'Keyboard shortcuts' }),
  ).toBeVisible();
});

test('/ leaves the full screen of the viewer', async ({ page }) => {
  await page.goto(FOLDER_URL);
  await keyLeadsTo(page, 'v', /\/view\//);
  const full = () => page.evaluate(() => document.fullscreenElement !== null);
  await page.keyboard.press('f');
  await expect.poll(full).toBe(true);
  // The viewer has seen the change too.
  await expect(page.locator('#imageFull>span')).toHaveClass(/fa-minimize/);
  await page.keyboard.press('/');
  await expect.poll(full).toBe(false);
  await expect(page.locator('nav #entry')).toBeFocused();
  await expect(page.locator('nav #entry')).toBeInViewport();
});
