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

// Messages to the user: notices of the page, shown as toasts by the
// page's script (js/notices.ts), rather than kept in the session.

import { test, expect, anonymous } from './fixtures';

test('a quick search tells on its results which filters it skipped', async ({
  page,
}) => {
  // The search boxes run the search language, which skips nothing, so
  // the quick search is reached by its address. Its word is found as a
  // person: the other symbols that can have the word are skipped. A
  // person is about the picture, so the search leads to the image
  // grid (where pictures open when no view was used yet), the page
  // with only Bootstrap's toasts.
  await page.goto('/search/quick?q=Alice');
  await expect(page).toHaveURL(/\/search\/images\/grid\/0\?.*skipped-/);
  await expect(
    page.locator('.toast-body', { hasText: 'were skipped' }),
  ).toContainText('had no results so they were skipped');
  // Only that page: its links don't keep them.
  await expect(page.locator('a[href*="skipped-"]')).toHaveCount(0);
});

test('the rescan button starts a rescan without leaving the page', async ({
  page,
}) => {
  // The rescan itself is faked: a real one would change the library
  // under the other tests.
  //
  // The page may load while the server's start-up scan still runs: the
  // rescan button then follows it, and its next update would replace the
  // faked rescan's button. So the scan is shown as done, and the test
  // waits for the button to stop following it.
  await page.route('**/status/rescan', (route) =>
    route.fulfill({
      json: {
        html: '<button class="btn btn-light" type="submit" form="rescan-form">Rescan</button>',
        active: false,
      },
    }),
  );
  let sent: { method: string; token: string | null } | null = null;
  await page.route('**/reload', async (route) => {
    const req = route.request();
    sent = {
      method: req.method(),
      token: req.headers()['x-xsrf-token'] ?? null,
    };
    await route.fulfill({
      json: {
        notice: { kind: 'success', text: 'Rescan triggered' },
        'rescan-status': {
          html: '<button class="btn btn-light" id="faked">Scanning 0%</button>',
          active: false,
        },
      },
    });
  });
  await page.goto('/curate');
  const token = await page
    .locator('meta[name=csrf-token]')
    .getAttribute('content');
  await expect(page.locator('#rescan-status')).toHaveAttribute(
    'data-active',
    'false',
  );
  await page.locator('#rescan-status button[form=rescan-form]').click();
  await expect(
    page.locator('.toast-body', { hasText: 'Rescan triggered' }),
  ).toBeVisible();
  expect(sent).toEqual({ method: 'POST', token });
  await expect(page.locator('#rescan-status #faked')).toBeVisible();
  await expect(page).toHaveURL(/\/curate$/);
});

test.describe('a failed login', () => {
  test.use(anonymous);

  test('shows the login page again, with the error', async ({ page }) => {
    await page.goto('/auth/login');
    await page.fill('#floatingUsername', 'tester');
    await page.fill('#floatingPassword', 'not the password');
    await page.click('form[action$="/login"] [type=submit]');
    await expect(
      page.locator('.toast-body', { hasText: 'Invalid' }),
    ).toContainText('Invalid username/password combination');
    await expect(page.locator('#floatingPassword')).toBeVisible();
  });
});
