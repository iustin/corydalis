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
import { describe, it, type TestContext } from 'node:test';

import { JSDOM } from 'jsdom';

import {
  type Clipboard,
  copyCommand,
  copyDraft,
  copyTarget,
  type DraftPage,
  draftUpdater,
  draftUrl,
  findDraftPage,
  isStale,
  setupEventDraft,
  UPDATE_DELAY,
} from './event-draft.ts';
import type { RequestEnv } from './http.ts';
import type { ToastKind } from './toast.ts';

/** The page as rendered by the server (templates/curate-event.hamlet). */
const PAGE = `
  <form id="event-draft" data-yaml-url="/curate/events/lake/yaml">
    <select id="event-kind">
      <option value="occasion">Occasion</option>
      <option value="birthday" selected>Birthday</option>
      <option value="day-to-day">Day-to-day</option>
    </select>
    <input id="event-name" type="text" value="Lake party">
    <fieldset id="event-people">
      <input type="checkbox" class="event-person" value="Ann" checked>
      <input type="checkbox" class="event-person" value="Bob">
      <input id="event-more-people" type="text">
    </fieldset>
  </form>
  <span id="event-target">'/pics/lake/corydalis.yaml'</span>
  <button id="event-copy-target" type="button">Copy the path</button>
  <pre id="event-yaml">served</pre>
  <button id="event-copy" type="button">Copy</button>
  <pre id="event-command">served command</pre>
  <button id="event-copy-command" type="button">Copy the command</button>`;

/** The page without the command (as for users who can't see paths). */
const PAGE_WITHOUT_COMMAND = PAGE.replace(
  /\s*<pre id="event-command">.*<\/pre>\s*<button id="event-copy-command".*<\/button>/s,
  '',
);

/** Silences console.error, returning its mock (to read its calls). */
function errors(t: TestContext) {
  return t.mock.method(console, 'error', () => {}).mock;
}

/** Returns a document holding the given HTML (in its body). */
function doc(html = PAGE): Document {
  return new JSDOM(`<body>${html}</body>`).window.document;
}

/** Returns the parts of a fresh page. */
function page(d: Document = doc()): DraftPage {
  const found = findDraftPage(d);
  assert.ok(found);
  return found;
}

/** Changes the page's fields (the name), to ask for another file. */
function edit(p: DraftPage): void {
  p.name.value += '!';
}

/** A notify that records its notifications. */
function recorder() {
  const shown: [string, ToastKind][] = [];
  return {
    shown,
    notify: (text: string, kind: ToastKind) => void shown.push([text, kind]),
  };
}

/**
 * A server answering each request for a file with the given reply (by
 * default, the file "file N" and the command "command N" for the Nth
 * request), recording the URLs.
 */
function server(
  reply: (n: number) => Promise<Response> = (n) =>
    Promise.resolve(
      Response.json({ yaml: `file ${n}`, command: `command ${n}` }),
    ),
) {
  const urls: string[] = [];
  const fetch = (input: string | URL | Request) => {
    urls.push(input instanceof Request ? input.url : input.toString());
    return reply(urls.length);
  };
  const env: RequestEnv = {
    fetch: fetch as typeof globalThis.fetch,
    pageUrl: 'http://localhost/',
  };
  return { env, urls };
}

/** The query of a URL, as pairs. */
function query(url: string): [string, string][] {
  return [...new URL(url, 'http://localhost/').searchParams];
}

describe('findDraftPage', () => {
  it('finds the parts of the page', () => {
    const found = page();
    assert.equal(found.yamlUrl, '/curate/events/lake/yaml');
    assert.equal(found.kind.id, 'event-kind');
  });
  it('finds the command and its button', () => {
    const found = page();
    assert.equal(found.command?.text.id, 'event-command');
    assert.equal(found.command?.copy.id, 'event-copy-command');
  });
  it('finds a page without the command, quietly', (t) => {
    const logged = errors(t);
    assert.ok(!PAGE_WITHOUT_COMMAND.includes('event-command'));
    assert.equal(page(doc(PAGE_WITHOUT_COMMAND)).command, null);
    assert.equal(logged.callCount(), 0);
  });
  it('gives nothing on other pages, quietly', (t) => {
    const logged = errors(t);
    assert.equal(findDraftPage(doc('<p>other</p>')), null);
    assert.equal(logged.callCount(), 0);
  });
  for (const part of [
    'event-draft',
    'event-kind',
    'event-name',
    'event-people',
    'event-more-people',
    'event-target',
    'event-copy-target',
    'event-yaml',
    'event-copy',
    'event-command',
    'event-copy-command',
  ]) {
    it(`gives nothing without ${part}, and logs it`, (t) => {
      const logged = errors(t);
      assert.equal(
        findDraftPage(doc(PAGE.replace(`id="${part}"`, 'id="other"'))),
        null,
      );
      assert.equal(logged.callCount(), part === 'event-draft' ? 0 : 1);
    });
  }
  it('gives nothing without the URL of the file, and logs it', (t) => {
    const logged = errors(t);
    assert.equal(
      findDraftPage(
        doc(PAGE.replace(' data-yaml-url="/curate/events/lake/yaml"', '')),
      ),
      null,
    );
    assert.equal(logged.callCount(), 1);
  });
});

describe('draftUrl', () => {
  it('asks for the file of the fields, with the checked and the other people', () => {
    const p = page();
    p.morePeople.value = 'Cid, Dan & Eve';
    const url = draftUrl(p);
    assert.ok(url.startsWith('/curate/events/lake/yaml?'));
    assert.deepEqual(query(url), [
      ['kind', 'birthday'],
      ['name', 'Lake party'],
      ['people', 'Ann'],
      ['more', 'Cid, Dan & Eve'],
    ]);
  });
  it('asks for every checked person, in order', () => {
    const p = page();
    for (const box of p.people.querySelectorAll<HTMLInputElement>(
      '.event-person',
    )) {
      box.checked = true;
    }
    assert.deepEqual(
      query(draftUrl(p)).filter(([key]) => key === 'people'),
      [
        ['people', 'Ann'],
        ['people', 'Bob'],
      ],
    );
  });
  it('asks for the file of a day-to-day folder', () => {
    const p = page();
    p.kind.value = 'day-to-day';
    assert.deepEqual(query(draftUrl(p))[0], ['kind', 'day-to-day']);
  });
});

describe('draftUpdater', () => {
  it('gets the file once the fields stop changing', async (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = page();
    const { env, urls } = server();
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY - 1);
    p.name.value = 'Party';
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY - 1);
    assert.equal(urls.length, 0);
    assert.equal(isStale(p), true);
    assert.equal(p.yaml.classList.contains('opacity-50'), true);
    t.mock.timers.tick(1);
    await updater.settled();
    assert.equal(urls.length, 1);
    assert.deepEqual(query(urls[0])[1], ['name', 'Party']);
    assert.equal(p.yaml.textContent, 'file 1');
    assert.equal(isStale(p), false);
    assert.equal(p.yaml.classList.contains('opacity-50'), false);
  });
  it('shows the command with the file', async (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = page();
    const updater = draftUpdater(p, () => undefined, server().env);
    edit(p);
    updater.changed();
    assert.equal(p.command?.text.classList.contains('opacity-50'), true);
    t.mock.timers.tick(UPDATE_DELAY);
    await updater.settled();
    assert.equal(p.command?.text.textContent, 'command 1');
    assert.equal(p.command?.text.classList.contains('opacity-50'), false);
  });
  it('gets the file for a page without the command', async () => {
    const p = page(doc(PAGE_WITHOUT_COMMAND));
    const { env } = server(() =>
      Promise.resolve(Response.json({ yaml: 'file', command: null })),
    );
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    await updater.settled();
    assert.equal(p.yaml.textContent, 'file');
    assert.equal(isStale(p), false);
  });
  it('gets the file at once when asked to settle', async () => {
    const p = page();
    const { env, urls } = server();
    const updater = draftUpdater(p, () => undefined, env);
    await updater.settled();
    assert.equal(urls.length, 0);
    edit(p);
    updater.changed();
    await updater.settled();
    assert.equal(urls.length, 1);
    assert.equal(p.yaml.textContent, 'file 1');
  });
  it('shows only the reply to the last request', async () => {
    const p = page();
    let answerFirst: (r: Response) => void = () => undefined;
    const { env } = server((n) =>
      n === 1
        ? new Promise((resolve) => (answerFirst = resolve))
        : Promise.resolve(Response.json({ yaml: 'second' })),
    );
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    const first = updater.settled();
    edit(p);
    updater.changed();
    await updater.settled();
    answerFirst(Response.json({ yaml: 'first' }));
    await first;
    assert.equal(p.yaml.textContent, 'second');
    assert.equal(isStale(p), false);
  });
  it('ignores the failure of an earlier request', async (t) => {
    const logged = errors(t);
    const p = page();
    let failFirst: (r: Response) => void = () => undefined;
    const { env } = server((n) =>
      n === 1
        ? new Promise((resolve) => (failFirst = resolve))
        : Promise.resolve(Response.json({ yaml: 'second' })),
    );
    const { shown, notify } = recorder();
    const updater = draftUpdater(p, notify, env);
    edit(p);
    updater.changed();
    const first = updater.settled();
    edit(p);
    updater.changed();
    await updater.settled();
    failFirst(new Response('', { status: 500, statusText: 'Oops' }));
    await first;
    assert.equal(p.yaml.textContent, 'second');
    assert.equal(isStale(p), false);
    assert.equal(shown.length, 0);
    assert.equal(logged.callCount(), 0);
  });
  it('asks once when settling while a change waits', async (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = page();
    const { env, urls } = server();
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    await updater.settled();
    t.mock.timers.tick(UPDATE_DELAY);
    await updater.settled();
    assert.equal(urls.length, 1);
  });
  it("doesn't ask again for the file it asked for", (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = page();
    const { env, urls } = server();
    const updater = draftUpdater(p, () => undefined, env);
    // The fields of the file shown.
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(urls.length, 0);
    assert.equal(isStale(p), false);
    edit(p);
    updater.changed();
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY);
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(urls.length, 1);
  });
  for (const fails of [false, true]) {
    it(`ignores an earlier request ${fails ? 'failing' : 'answered'} while a change waits`, async (t) => {
      t.mock.timers.enable({ apis: ['setTimeout'] });
      const logged = errors(t);
      const p = page();
      let answerFirst: (r: Response) => void = () => undefined;
      const { env, urls } = server((n) =>
        n === 1
          ? new Promise((resolve) => (answerFirst = resolve))
          : Promise.resolve(Response.json({ yaml: 'second' })),
      );
      const { shown, notify } = recorder();
      const updater = draftUpdater(p, notify, env);
      edit(p);
      updater.changed();
      t.mock.timers.tick(UPDATE_DELAY);
      assert.equal(urls.length, 1);
      edit(p);
      updater.changed();
      answerFirst(
        fails
          ? new Response('', { status: 500, statusText: 'Oops' })
          : Response.json({ yaml: 'first' }),
      );
      // Let the first reply arrive, the change still waiting.
      for (let i = 0; i < 5; i++) {
        await new Promise((resolve) => setImmediate(resolve));
      }
      assert.equal(p.yaml.textContent, 'served');
      assert.equal(isStale(p), true);
      assert.equal(shown.length, 0);
      // (Not node's own warnings, such as that mock timers are new.)
      assert.equal(
        logged.calls.filter((c) => String(c.arguments[0]).includes('yaml'))
          .length,
        0,
      );
      t.mock.timers.tick(UPDATE_DELAY);
      await updater.settled();
      assert.equal(urls.length, 2);
      assert.equal(p.yaml.textContent, 'second');
      assert.equal(isStale(p), false);
    });
  }
  it('settles on a request made while waiting for an earlier one', async (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = page();
    const answers: ((r: Response) => void)[] = [];
    const { env } = server(
      () => new Promise((resolve) => answers.push(resolve)),
    );
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY);
    let settled = false;
    const done = updater.settled().then(() => (settled = true));
    edit(p);
    updater.changed();
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(answers.length, 2);
    answers[0](Response.json({ yaml: 'first' }));
    for (let i = 0; i < 5; i++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    assert.equal(settled, false);
    answers[1](Response.json({ yaml: 'second' }));
    await done;
    assert.equal(p.yaml.textContent, 'second');
  });
  it('settles on the file of a change made while waiting', async () => {
    const p = page();
    const { env, urls } = server();
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    const done = updater.settled();
    edit(p);
    updater.changed();
    await done;
    assert.equal(urls.length, 2);
    assert.equal(p.yaml.textContent, 'file 2');
    assert.equal(isStale(p), false);
  });
  it('says when getting the file fails, which stays stale', async (t) => {
    const logged = errors(t);
    const p = page();
    const { env } = server(() =>
      Promise.resolve(new Response('', { status: 500, statusText: 'Oops' })),
    );
    const { shown, notify } = recorder();
    const updater = draftUpdater(p, notify, env);
    edit(p);
    updater.changed();
    await updater.settled();
    assert.equal(p.yaml.textContent, 'served');
    assert.equal(isStale(p), true);
    assert.equal(logged.callCount(), 1);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'danger');
    assert.match(shown[0][0], /500 Oops/);
  });
  it('disables the name and people of a day-to-day folder, and enables them back', (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const p = page();
    const updater = draftUpdater(p, () => undefined, server().env);
    p.kind.value = 'day-to-day';
    updater.changed();
    assert.equal(p.name.disabled, true);
    assert.equal(p.people.disabled, true);
    p.kind.value = 'occasion';
    updater.changed();
    assert.equal(p.name.disabled, false);
    assert.equal(p.people.disabled, false);
  });
});

describe('copyDraft', () => {
  it('copies the file', async () => {
    const p = page();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    const { shown, notify } = recorder();
    await copyDraft(p, notify, clipboard);
    assert.deepEqual(copied, ['served']);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'success');
  });
  it("doesn't copy a stale file", async (t) => {
    errors(t);
    const p = page();
    const { env } = server(() => Promise.reject(new Error('offline')));
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    await updater.settled();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    const { shown, notify } = recorder();
    await copyDraft(p, notify, clipboard);
    assert.deepEqual(copied, []);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'danger');
  });
  it('selects the file if copying fails, and says why', async (t) => {
    const logged = errors(t);
    const p = page();
    const clipboard: Clipboard = {
      writeText: () => Promise.reject(new Error('denied')),
    };
    const { shown, notify } = recorder();
    await copyDraft(p, notify, clipboard);
    assert.equal(logged.callCount(), 1);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'danger');
    assert.match(shown[0][0], /denied/);
    assert.equal(p.form.ownerDocument.getSelection()?.toString(), 'served');
  });
  it("doesn't fail if copying throws", async (t) => {
    errors(t);
    const p = page();
    const clipboard: Clipboard = {
      writeText: () => {
        throw new Error('broken');
      },
    };
    const { shown, notify } = recorder();
    await copyDraft(p, notify, clipboard);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'danger');
    assert.match(shown[0][0], /broken/);
  });
  it('selects the file without a clipboard', async () => {
    const p = page();
    const { shown, notify } = recorder();
    await copyDraft(p, notify, undefined);
    assert.equal(shown[0][1], 'warning');
    assert.equal(p.form.ownerDocument.getSelection()?.toString(), 'served');
  });
});

describe('copyCommand', () => {
  it('copies the command', async () => {
    const p = page();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    const { shown, notify } = recorder();
    await copyCommand(p, notify, clipboard);
    assert.deepEqual(copied, ['served command']);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'success');
    assert.match(shown[0][0], /the command/);
  });
  it("doesn't copy a stale command", async (t) => {
    errors(t);
    const p = page();
    const { env } = server(() => Promise.reject(new Error('offline')));
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    await updater.settled();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    const { shown, notify } = recorder();
    await copyCommand(p, notify, clipboard);
    assert.deepEqual(copied, []);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'danger');
    assert.match(shown[0][0], /the command/);
  });
  it('selects the command without a clipboard', async () => {
    const p = page();
    const { shown, notify } = recorder();
    await copyCommand(p, notify, undefined);
    assert.equal(shown[0][1], 'warning');
    assert.equal(
      p.form.ownerDocument.getSelection()?.toString(),
      'served command',
    );
  });
  it('does nothing on a page without the command', async () => {
    const p = page(doc(PAGE_WITHOUT_COMMAND));
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    const { shown, notify } = recorder();
    await copyCommand(p, notify, clipboard);
    assert.deepEqual(copied, []);
    assert.equal(shown.length, 0);
  });
});

describe('copyTarget', () => {
  it('copies the path, quotes included', async () => {
    const p = page();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    const { shown, notify } = recorder();
    await copyTarget(p, notify, clipboard);
    assert.deepEqual(copied, ["'/pics/lake/corydalis.yaml'"]);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'success');
    assert.match(shown[0][0], /the path/);
  });
  it('copies the path even if the file is stale', async (t) => {
    errors(t);
    const p = page();
    const { env } = server(() => Promise.reject(new Error('offline')));
    const updater = draftUpdater(p, () => undefined, env);
    edit(p);
    updater.changed();
    await updater.settled();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    await copyTarget(p, () => undefined, clipboard);
    assert.deepEqual(copied, ["'/pics/lake/corydalis.yaml'"]);
  });
  it('selects the path if copying fails, and says why', async (t) => {
    const logged = errors(t);
    const p = page();
    const clipboard: Clipboard = {
      writeText: () => Promise.reject(new Error('denied')),
    };
    const { shown, notify } = recorder();
    await copyTarget(p, notify, clipboard);
    assert.equal(logged.callCount(), 1);
    assert.equal(shown.length, 1);
    assert.equal(shown[0][1], 'danger');
    assert.match(shown[0][0], /the path.*denied/);
    assert.equal(
      p.form.ownerDocument.getSelection()?.toString(),
      "'/pics/lake/corydalis.yaml'",
    );
  });
  it('selects the path without a clipboard', async () => {
    const p = page();
    const { shown, notify } = recorder();
    await copyTarget(p, notify, undefined);
    assert.equal(shown[0][1], 'warning');
    assert.match(shown[0][0], /the path/);
    assert.equal(
      p.form.ownerDocument.getSelection()?.toString(),
      "'/pics/lake/corydalis.yaml'",
    );
  });
});

describe('setupEventDraft', () => {
  /** Fires the given event on a field, as the browser does. */
  function fire(field: HTMLElement, type: string): void {
    field.dispatchEvent(
      new field.ownerDocument.defaultView!.Event(type, { bubbles: true }),
    );
  }

  it("keeps the server's file until a field changes", async (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const d = doc();
    const { env, urls } = server();
    setupEventDraft(() => undefined, d, undefined, env);
    const p = page(d);
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(urls.length, 0);
    assert.equal(p.yaml.textContent, 'served');
    p.name.value = 'Party';
    fire(p.name, 'input');
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(urls.length, 1);
  });
  it('follows a field that only says it changed', (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const d = doc();
    const { env, urls } = server();
    setupEventDraft(() => undefined, d, undefined, env);
    const p = page(d);
    p.kind.value = 'day-to-day';
    fire(p.kind, 'change');
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(urls.length, 1);
    assert.equal(p.name.disabled, true);
  });
  it('asks once for an edit followed by Copy', async (t) => {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const d = doc();
    const { env, urls } = server();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    setupEventDraft(() => undefined, d, clipboard, env);
    const p = page(d);
    edit(p);
    fire(p.name, 'input');
    // Leaving the field for the button.
    fire(p.name, 'change');
    p.copy.click();
    for (let i = 0; i < 10 && copied.length === 0; i++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    t.mock.timers.tick(UPDATE_DELAY);
    assert.equal(urls.length, 1);
    assert.deepEqual(copied, ['file 1']);
  });
  it('copies on the button, the file of the last change', async () => {
    const d = doc();
    const { env, urls } = server();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    setupEventDraft(() => undefined, d, clipboard, env);
    const p = page(d);
    edit(p);
    fire(p.name, 'input');
    p.copy.click();
    // The request, its reply and the copy each take a turn.
    for (let i = 0; i < 10 && copied.length === 0; i++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    assert.equal(urls.length, 1);
    assert.deepEqual(copied, ['file 1']);
  });
  it('copies on the command button, the command of the last change', async () => {
    const d = doc();
    const { env, urls } = server();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    setupEventDraft(() => undefined, d, clipboard, env);
    const p = page(d);
    edit(p);
    fire(p.name, 'input');
    p.command?.copy.click();
    for (let i = 0; i < 10 && copied.length === 0; i++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    assert.equal(urls.length, 1);
    assert.deepEqual(copied, ['command 1']);
  });
  it('sets up a page without the command', async () => {
    const d = doc(PAGE_WITHOUT_COMMAND);
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    setupEventDraft(() => undefined, d, clipboard, server().env);
    page(d).copy.click();
    for (let i = 0; i < 10 && copied.length === 0; i++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    assert.deepEqual(copied, ['served']);
  });
  it('copies the path on its button, without asking for the file', async () => {
    const d = doc();
    const { env, urls } = server();
    const copied: string[] = [];
    const clipboard: Clipboard = {
      writeText: (text) => (copied.push(text), Promise.resolve()),
    };
    setupEventDraft(() => undefined, d, clipboard, env);
    const p = page(d);
    p.copyTarget.click();
    for (let i = 0; i < 10 && copied.length === 0; i++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    assert.deepEqual(copied, ["'/pics/lake/corydalis.yaml'"]);
    assert.equal(urls.length, 0);
  });
  it("doesn't submit the form", () => {
    const d = doc();
    setupEventDraft(() => undefined, d, undefined, server().env);
    const event = new d.defaultView!.Event('submit', { cancelable: true });
    d.getElementById('event-draft')?.dispatchEvent(event);
    assert.equal(event.defaultPrevented, true);
  });
  it('does nothing on other pages', () => {
    assert.doesNotThrow(() =>
      setupEventDraft(() => undefined, doc('<p>other</p>'), undefined),
    );
  });
});
