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
import { describe, it } from 'node:test';

import { JSDOM } from 'jsdom';

import { CSRF_HEADER } from './csrf.ts';
import { SESSION_EXPIRED_MESSAGE } from './http.ts';
import { setupLiveUpdates } from './live-update.ts';
import {
  RESCAN_STARTED,
  type RescanEnv,
  setupRescanForms,
  startRescan,
} from './rescan.ts';
import type { ToastKind } from './toast.ts';

const PAGE_URL = 'https://cory.example/curate';

/** The navigation bar's rescan form, and its rescan status. */
const NAVBAR = `
  <form id="rescan-form" action="/reload" method="post" data-rescan></form>
  <span id="rescan-status" data-live-url="/status/rescan" data-active="false"
    ><button>Rescan</button></span>`;

function page(html: string): Document {
  return new JSDOM(`<body>${html}</body>`, {
    url: PAGE_URL,
    pretendToBeVisual: true,
  }).window.document;
}

const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), {
    status,
    headers: { 'Content-Type': 'application/json' },
  });

/** Lets pending requests, and the handling of their replies, finish. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 0));

/**
 * Fakes for rescan requests: each request gets the next of `answers`
 * (an Error is a failed request); live updates are only scheduled, not
 * run.
 */
function harness(answers: (Response | Error)[]) {
  const sent: [string, string | undefined, Headers][] = [];
  const notes: [string, ToastKind][] = [];
  const scheduled: number[] = [];
  const fetch = (url: string, init?: RequestInit) => {
    sent.push([url, init?.method, new Headers(init?.headers)]);
    const answer = answers.shift() ?? new Error('no more answers');
    return answer instanceof Error
      ? Promise.reject(answer)
      : Promise.resolve(answer);
  };
  const env: RescanEnv = {
    notify: (text, kind) => notes.push([text, kind]),
    request: {
      fetch: fetch as typeof globalThis.fetch,
      pageUrl: PAGE_URL,
      csrfToken: () => 'token',
    },
    liveUpdates: {
      schedule: (_fn, ms) => scheduled.push(ms),
    },
  };
  return { env, sent, notes, scheduled };
}

/** The status page's live part, showing a finished rescan. */
const STATUS_PAGE = `
  <div id="status-live" data-live-url="/status/live" data-active="false"
    >All work completed</div>`;

const REPLY = {
  notice: { kind: 'success', text: 'Rescan triggered' },
  'rescan-status': { html: '<button>Scanning 0%</button>', active: true },
};

describe('startRescan', () => {
  it('posts, then shows the notice and the new rescan status', async () => {
    const doc = page(NAVBAR);
    const h = harness([json(REPLY)]);
    await startRescan('/reload', doc, h.env);
    assert.equal(h.sent.length, 1);
    const [url, method, headers] = h.sent[0];
    assert.equal(url, '/reload');
    assert.equal(method, 'POST');
    assert.equal(headers.get('Accept'), 'application/json');
    assert.equal(headers.get(CSRF_HEADER), 'token');
    assert.deepEqual(h.notes, [['Rescan triggered', 'success']]);
    const part = doc.getElementById('rescan-status')!;
    assert.equal(part.innerHTML, REPLY['rescan-status'].html);
    assert.equal(part.getAttribute('data-active'), 'true');
    // And follows the rescan.
    assert.equal(h.scheduled.length, 1);
  });
  it("follows the rescan in the page's other live parts", async () => {
    const doc = page(NAVBAR + STATUS_PAGE);
    const h = harness([json(REPLY)]);
    await startRescan('/reload', doc, h.env);
    const live = doc.getElementById('status-live')!;
    assert.equal(live.getAttribute('data-active'), 'true');
    // Shown as it was until its first update.
    assert.equal(live.innerHTML, 'All work completed');
    // The rescan status, and the status page.
    assert.equal(h.scheduled.length, 2);
  });
  it('leaves live parts already following a rescan as they were', async () => {
    const doc = page(
      NAVBAR + STATUS_PAGE.replace('data-active="false"', 'data-active="true"'),
    );
    const h = harness([json(REPLY)]);
    assert.equal(setupLiveUpdates(doc, h.env.liveUpdates), 1);
    await startRescan('/reload', doc, h.env);
    // Only the rescan status started.
    assert.equal(h.scheduled.length, 2);
  });
  // E.g. the start-up scan ending as the rescan starts: the replies to
  // the updates under way say it ended, but the rescan runs.
  it('drops the replies to updates under way, from before the rescan', async () => {
    const doc = page(
      (NAVBAR + STATUS_PAGE).replace(
        /data-active="false"/g,
        'data-active="true"',
      ),
    );
    const updates: ((reply: Response) => void)[] = [];
    let scheduled: (() => void)[] = [];
    const fetch = (url: string) =>
      url === '/reload'
        ? Promise.resolve(json(REPLY))
        : new Promise<Response>((resolve) => updates.push(resolve));
    const request = {
      fetch: fetch as typeof globalThis.fetch,
      pageUrl: PAGE_URL,
      csrfToken: () => 'token',
    };
    const liveUpdates = {
      request,
      schedule: (fn: () => void) => scheduled.push(fn),
    };
    assert.equal(setupLiveUpdates(doc, liveUpdates), 2);
    // Both updates under way.
    scheduled.forEach((fn) => fn());
    scheduled = [];
    assert.equal(updates.length, 2);
    await startRescan('/reload', doc, {
      notify: () => {},
      request,
      liveUpdates,
    });
    const ended = { html: 'All work completed', active: false };
    updates.forEach((resolve) => resolve(json(ended)));
    await settle();
    const button = doc.getElementById('rescan-status')!;
    assert.equal(button.innerHTML, REPLY['rescan-status'].html);
    assert.equal(button.getAttribute('data-active'), 'true');
    const live = doc.getElementById('status-live')!;
    assert.equal(live.getAttribute('data-active'), 'true');
    // Both still followed.
    assert.equal(scheduled.length, 2);
  });
  it('leaves the live parts alone if the rescan failed', async () => {
    const doc = page(NAVBAR + STATUS_PAGE);
    const h = harness([json({}, 500)]);
    await startRescan('/reload', doc, h.env);
    assert.equal(
      doc.getElementById('status-live')!.getAttribute('data-active'),
      'false',
    );
    assert.equal(h.scheduled.length, 0);
  });
  it('tells about a failed request', async () => {
    const doc = page(NAVBAR);
    const h = harness([json({}, 500)]);
    await startRescan('/reload', doc, h.env);
    assert.equal(h.notes.length, 1);
    assert.match(h.notes[0][0], /^Could not start a rescan: 500/);
    assert.equal(h.notes[0][1], 'danger');
    assert.equal(
      doc.getElementById('rescan-status')!.innerHTML,
      '<button>Rescan</button>',
    );
  });
  it('tells about an expired session', async () => {
    const h = harness([json({}, 401)]);
    await startRescan('/reload', page(NAVBAR), h.env);
    assert.deepEqual(h.notes, [[SESSION_EXPIRED_MESSAGE, 'danger']]);
  });
  it('copes with a page without rescan status', async () => {
    const h = harness([json(REPLY)]);
    await startRescan('/reload', page(''), h.env);
    assert.deepEqual(h.notes, [['Rescan triggered', 'success']]);
    assert.equal(h.scheduled.length, 0);
  });
  it('copes with a reply without notice or status', async (t) => {
    const error = t.mock.method(console, 'error', () => {});
    const doc = page(NAVBAR);
    const h = harness([json({})]);
    await startRescan('/reload', doc, h.env);
    assert.deepEqual(h.notes, [[RESCAN_STARTED, 'success']]);
    assert.equal(error.mock.callCount(), 1);
    assert.equal(
      doc.getElementById('rescan-status')!.innerHTML,
      '<button>Rescan</button>',
    );
  });
  for (const body of [null, 'x', 1]) {
    it(`copes with a reply that isn't an object: ${String(body)}`, async (t) => {
      const error = t.mock.method(console, 'error', () => {});
      const doc = page(NAVBAR);
      const h = harness([json(body)]);
      await startRescan('/reload', doc, h.env);
      assert.deepEqual(h.notes, [[RESCAN_STARTED, 'success']]);
      assert.equal(error.mock.callCount(), 2);
    });
  }
  it('keeps the rescan status for a broken one', async (t) => {
    const error = t.mock.method(console, 'error', () => {});
    const doc = page(NAVBAR);
    const h = harness([json({ ...REPLY, 'rescan-status': { html: 1 } })]);
    await startRescan('/reload', doc, h.env);
    assert.deepEqual(h.notes, [['Rescan triggered', 'success']]);
    assert.equal(
      doc.getElementById('rescan-status')!.innerHTML,
      '<button>Rescan</button>',
    );
    assert.equal(error.mock.callCount(), 1);
  });
});

describe('setupRescanForms', () => {
  it('sets up the marked forms only', () => {
    const doc = page(
      `${NAVBAR}
       <form action="/reload" method="post" data-rescan></form>
       <form action="/other" method="post"></form>`,
    );
    assert.equal(setupRescanForms(harness([]).env, doc), 2);
  });
  it('starts the rescan instead of submitting the form', async () => {
    const doc = page(NAVBAR);
    const h = harness([json(REPLY)]);
    setupRescanForms(h.env, doc);
    const form = doc.getElementById('rescan-form')!;
    const event = new doc.defaultView!.Event('submit', { cancelable: true });
    form.dispatchEvent(event);
    assert.ok(event.defaultPrevented);
    await settle();
    assert.equal(h.sent.length, 1);
    assert.equal(h.sent[0][0], 'https://cory.example/reload');
    assert.deepEqual(h.notes, [['Rescan triggered', 'success']]);
  });
  it('leaves other forms alone', () => {
    const doc = page('<form id="f" action="/other" method="post"></form>');
    const h = harness([]);
    setupRescanForms(h.env, doc);
    const event = new doc.defaultView!.Event('submit', { cancelable: true });
    doc.getElementById('f')!.dispatchEvent(event);
    assert.ok(!event.defaultPrevented);
    assert.equal(h.sent.length, 0);
  });
});
