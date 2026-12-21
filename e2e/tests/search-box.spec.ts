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

// The search boxes (the navigation bar's, and the home page's): a
// search typed into one, in the search language, leads to its folders
// or its pictures, whose page tells it and whose links keep it as
// text; one that can't be read is answered with what is wrong, in a
// page that has it ready to be corrected.

import { test, expect } from './fixtures';

test('a search typed into the navigation bar leads to its results', async ({
  page,
}) => {
  await page.goto('/search/images/list');
  // A person is about the picture, so the search leads to pictures,
  // in the view used last.
  const entry = page.locator('nav #entry');
  await entry.fill('Alice   2022');
  await Promise.all([
    page.waitForURL(/\/search\/images\/list\?q=/),
    entry.press('Enter'),
  ]);
  // The address has the search as the language writes it.
  expect(new URL(page.url()).searchParams.get('q')).toBe('alice 2022');
  // The page tells it as text, not as the many filters of its words.
  await expect(page.locator('#main i', { hasText: 'alice 2022' })).toHaveText(
    'alice 2022',
  );
  // The box has it too, to be changed there.
  await expect(page.locator('nav #entry')).toHaveValue('alice 2022');
  // And its links keep the text.
  const links = page.locator('#imagelist a[href*="/view/"]');
  await expect(links.first()).toHaveAttribute('href', /\?q=alice%202022$/);
});

test('a search typed on the home page leads to its results', async ({
  page,
}) => {
  await page.goto('/');
  const form = page.locator('#main form', {
    has: page.locator('#home-entry'),
  });
  // Its label leads to it, and not to the navigation bar's box.
  await page.getByLabel('Search', { exact: true }).last().fill('zurich');
  await expect(form.locator('#home-entry')).toHaveValue('zurich');
  // A place is about the folder as a whole, so it leads to folders.
  await Promise.all([
    page.waitForURL(/\/search\/folders\/(covers|list)\?q=zurich$/),
    form.locator('button[type=submit]').click(),
  ]);
  await expect(page.locator('#main i', { hasText: 'zurich' })).toHaveText(
    'zurich',
  );
});

test('a search that can not be read is corrected in the page that says so', async ({
  page,
  consoleErrors,
}) => {
  consoleErrors.allow(/status of 400/);
  await page.goto('/search/images/list');
  const entry = page.locator('nav #entry');
  await entry.fill('countri:italy');
  const [answer] = await Promise.all([
    page.waitForResponse((r) => new URL(r.url()).pathname === '/search'),
    entry.press('Enter'),
  ]);
  expect(answer.status()).toBe(400);
  // The page names the field that was typed, and the one that exists.
  const wrong = page.locator('#search-mistake-what');
  await expect(wrong).toContainText('countri');
  await expect(wrong).toContainText('"country"');
  // It has what was typed, ready to be corrected and sent again.
  const again = page.locator('#search-again');
  await expect(again).toHaveValue('countri:italy');
  await expect(again).toBeFocused();
  await again.fill('country:switzerland');
  await Promise.all([
    page.waitForURL(/\/search\/folders\/(covers|list)\?q=/),
    again.press('Enter'),
  ]);
  expect(new URL(page.url()).searchParams.get('q')).toBe('country:switzerland');
});

test('the help of the search language runs its examples', async ({ page }) => {
  // From the home page, under its search box.
  await page.goto('/');
  await Promise.all([
    page.waitForURL(/\/search\/help$/),
    page.locator('#main a[href$="/search/help"]').click(),
  ]);
  // An example is a link that runs it.
  const example = page.locator('#search-help-examples a', {
    hasText: 'rating>=4',
  });
  await Promise.all([
    page.waitForURL(/\/search\/images\/[a-z]+(\/0)?\?q=/),
    example.click(),
  ]);
  expect(new URL(page.url()).searchParams.get('q')).toBe('rating>=4');
  await expect(page.locator('nav #entry')).toHaveValue('rating>=4');
});
