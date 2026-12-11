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

// The event page of a folder under Curate: the script (js/event-draft.ts)
// keeps the server's corydalis.yaml until a field changes, then updates it
// as the fields change, and copies it, its path or the command writing it.

import { test, expect, FOLDER } from './fixtures';

const URL = `/curate/events/${encodeURIComponent(FOLDER)}`;

test('the event page updates and copies the corydalis.yaml', async ({
  page,
  context,
}) => {
  await context.grantPermissions(['clipboard-read', 'clipboard-write']);
  // The file as the server wrote it, before the script runs.
  const served = await (await page.request.get(URL)).text();
  await page.goto(URL);
  const servedYaml = await page.evaluate(
    (html) =>
      new DOMParser()
        .parseFromString(html, 'text/html')
        .getElementById('event-yaml')?.textContent,
    served,
  );
  const yaml = page.locator('#event-yaml');
  expect(servedYaml).toContain('kind: ');
  expect(await yaml.textContent()).toBe(servedYaml);
  // Nothing brings back the fields of an earlier visit.
  await expect(page.locator('#event-draft')).toHaveAttribute(
    'autocomplete',
    'off',
  );

  await page.selectOption('#event-kind', 'birthday');
  await page.fill('#event-name', 'Lake party');
  await expect(yaml).toContainText('name: Lake party');
  await expect(yaml).toContainText('kind: birthday');

  await page.selectOption('#event-kind', 'day-to-day');
  await expect(page.locator('#event-name')).toBeDisabled();
  await expect(yaml).toHaveText('kind: day-to-day');

  await page.click('#event-copy');
  await expect(page.locator('.toast-body').last()).toContainText('Copied');
  expect(await page.evaluate(() => navigator.clipboard.readText())).toBe(
    'kind: day-to-day\n',
  );
});

test('a triple click selects only the path, and its button copies it', async ({
  page,
  context,
}) => {
  await context.grantPermissions(['clipboard-read', 'clipboard-write']);
  await page.goto(URL);
  const target = page.locator('#event-target');
  const path = await target.textContent();
  expect(path).toMatch(/^'.*corydalis\.yaml'$/);
  // Its spaces are copied as they are (several in a row too).
  await expect(target.locator('.shell-quoted')).toHaveCSS(
    'white-space',
    'pre-wrap',
  );
  await target.click({ clickCount: 3 });
  expect(await page.evaluate(() => getSelection()?.toString())).toBe(path);

  await page.click('#event-copy-target');
  await expect(page.locator('.toast-body').last()).toContainText('the path');
  expect(await page.evaluate(() => navigator.clipboard.readText())).toBe(path);
});

test('the command button copies the command writing the file', async ({
  page,
  context,
}) => {
  await context.grantPermissions(['clipboard-read', 'clipboard-write']);
  await page.goto(URL);
  const path = await page.locator('#event-target').textContent();
  expect(path).toMatch(/^'.*corydalis\.yaml'$/);
  await page.selectOption('#event-kind', 'day-to-day');
  await expect(page.locator('#event-yaml')).toHaveText('kind: day-to-day');
  await expect(page.locator('#event-command')).not.toHaveClass(/opacity-50/);

  await page.click('#event-copy-command');
  await expect(page.locator('.toast-body').last()).toContainText('the command');
  expect(await page.evaluate(() => navigator.clipboard.readText())).toBe(
    `cat >| ${path} <<'EOF'\nkind: day-to-day\nEOF\n`,
  );
});
