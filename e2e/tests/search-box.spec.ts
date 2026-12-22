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
// page that has it ready to be corrected. While a search is typed, a
// box shows the server's suggestions (see js/suggest.ts).

import { test, expect, requestsInFlight, type Page } from './fixtures';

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

/** Resolves once the server has answered the suggestions for a text. */
function suggestionsFor(page: Page, text: string) {
  return page.waitForResponse((response) => {
    const url = new URL(response.url());
    return (
      url.pathname === '/search/complete' && url.searchParams.get('q') === text
    );
  });
}

test('a search box suggests fields and values for what is typed', async ({
  page,
}) => {
  await page.goto('/search/folders/list');
  const start = page.url();
  const entry = page.locator('nav #entry');
  const rows = page.locator('nav [role=listbox] [role=option]');
  // A plain word: the values of the library that hold it, a city of
  // the sample library first. (What a row says is the server's, and
  // checked in its tests.)
  await entry.pressSequentially('ky');
  await expect(rows.first()).toHaveAttribute('data-writes', 'city=Kyoto ');
  await expect(rows.first()).toContainText('Kyoto');
  await expect(rows.first().locator('mark')).toHaveText('Ky');
  await expect(entry).toHaveAttribute('aria-expanded', 'true');
  // The keys pick a row, which writes its term. The box keeps the
  // focus, and no search is run.
  await entry.press('ArrowDown');
  await expect(rows.first()).toHaveAttribute('aria-selected', 'true');
  await expect(entry).toHaveAttribute(
    'aria-activedescendant',
    (await rows.first().getAttribute('id'))!,
  );
  await entry.press('Enter');
  await expect(entry).toHaveValue('city=Kyoto ');
  await expect(entry).toBeFocused();
  await expect(rows).toHaveCount(0);
  expect(page.url()).toBe(start);
  // The start of a field's name: the field. A click picks it, and its
  // values follow at once.
  // The list of `co` has that field too, and a click on a list that
  // waits to be replaced does nothing: so wait for the list of `cou`.
  const answered = suggestionsFor(page, 'city=Kyoto cou');
  await entry.pressSequentially('cou');
  await answered;
  await page
    .locator('nav [role=option][data-writes="city=Kyoto country:"]')
    .click();
  await expect(entry).toHaveValue('city=Kyoto country:');
  await expect(entry).toBeFocused();
  await page
    .locator('nav [role=option][data-writes="city=Kyoto country=Japan "]')
    .click();
  await expect(entry).toHaveValue('city=Kyoto country=Japan ');
  await expect(rows).toHaveCount(0);
  // With no active row, Enter runs the search.
  await Promise.all([
    page.waitForURL(/\/search\/folders\/(covers|list)\?q=/),
    entry.press('Enter'),
  ]);
  expect(new URL(page.url()).searchParams.get('q')).toBe(
    'city=Kyoto country=Japan',
  );
});

test('the list of the home page opens over its box, and scrolls', async ({
  page,
}) => {
  await page.goto('/');
  const home = page.locator('#home-entry');
  const list = page.locator('#main [role=listbox]');
  const rows = list.locator('[role=option]');
  // The box is at the end of the page, so its list has no room under
  // it and opens over the box. The page keeps its height. If the page
  // grew by the list, it would shrink when a press on the search
  // button closes the list, and the button would move from under the
  // mouse.
  await home.scrollIntoViewIfNeeded();
  const height = () => page.evaluate(() => document.body.scrollHeight);
  const before = await height();
  await home.pressSequentially('has:');
  // A word after `has:`. The lists on the way there (of `ha`, `has`)
  // start with the field itself, which writes `has:` alone.
  await expect(rows.first()).toHaveAttribute('data-writes', /^has:\S/);
  await expect(list).toBeInViewport({ ratio: 1 });
  expect(await height()).toBe(before);
  const box = (await home.boundingBox())!;
  const shown = (await list.boundingBox())!;
  expect(shown.y + shown.height).toBeLessThanOrEqual(box.y);
  // It has more rows than fit, so it scrolls. ArrowUp, with no active
  // row, leads to its last row, which is scrolled to.
  expect(await list.evaluate((ul) => ul.scrollHeight > ul.clientHeight)).toBe(
    true,
  );
  await home.press('ArrowUp');
  await expect(rows.last()).toHaveAttribute('aria-selected', 'true');
  await expect(rows.last()).toBeInViewport({ ratio: 1 });
  // Escape closes the list and keeps the text.
  await home.press('Escape');
  await expect(list).toHaveCount(0);
  await expect(home).toHaveValue('has:');
});

test('each search box of the home page has a list of its own', async ({
  page,
}) => {
  await page.goto('/');
  const home = page.locator('#home-entry');
  const list = page.locator('#main [role=listbox]');
  await home.pressSequentially('ky');
  await expect(list.locator('[role=option]').first()).toContainText('Kyoto');
  const homeListId = await list.getAttribute('id');
  // The navigation bar's box has a list with other ids, which opens
  // under it and stays inside the window.
  const entry = page.locator('nav #entry');
  await entry.pressSequentially('ky');
  const navList = page.locator('nav [role=listbox]');
  await expect(navList.locator('[role=option]').first()).toContainText('Kyoto');
  expect(await navList.getAttribute('id')).not.toBe(homeListId);
  await expect(navList).toBeInViewport({ ratio: 1 });
  const navBox = (await entry.boundingBox())!;
  expect((await navList.boundingBox())!.y).toBeGreaterThanOrEqual(
    navBox.y + navBox.height,
  );
  // The list of the box that was left is gone.
  await expect(list).toHaveCount(0);
  await expect(page.locator('[role=listbox]')).toHaveCount(1);
});

test('a search box suggests nothing once the session has ended', async ({
  page,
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
  await page.goto('/search/folders/list');
  const entry = page.locator('nav #entry');
  await entry.pressSequentially('ky');
  await expect(page.locator('nav [role=option]').first()).toBeVisible();
  // The session ends. The server now refuses the request (401), with
  // no redirect to the login page.
  //
  // Each reply of the server renews the session cookie, so a reply
  // that arrives after the cookies are cleared would bring the session
  // back. So nothing may be under way when they are cleared.
  await expect(page.locator('#rescan-status')).toHaveAttribute(
    'data-active',
    'false',
  );
  await expect.poll(() => inFlight.size).toBe(0);
  await page.context().clearCookies();
  consoleErrors.allow(/Failed to load resource: .* status of 401/);
  consoleErrors.allow(/Could not get the suggestions for the search/);
  const [answer] = await Promise.all([
    page.waitForResponse(
      (r) => new URL(r.url()).pathname === '/search/complete',
    ),
    entry.pressSequentially('o'),
  ]);
  expect(answer.status()).toBe(401);
  await expect(page.locator('[role=listbox]')).toHaveCount(0);
  await expect(entry).toHaveAttribute('aria-expanded', 'false');
  // The box still takes a search: Enter leads to the login page, as
  // for any page without a session.
  await Promise.all([page.waitForURL(/\/auth\/login/), entry.press('Enter')]);
});
