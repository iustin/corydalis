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

import { SESSION_EXPIRED_MESSAGE } from './http.ts';
import {
  type LiveUpdatesEnv,
  LATENCY_FACTOR,
  MAX_RETRY_INTERVAL,
  MAX_UPDATE_INTERVAL,
  MIN_UPDATE_INTERVAL,
  UPDATE_INTERVAL,
  applyLiveUpdate,
  dropUpdatesUnderWay,
  retryInterval,
  setupLiveUpdates,
  smoothLatency,
  startLiveUpdates,
  updateInterval,
} from './live-update.ts';
import type { ToastKind } from './toast.ts';

/** A part updated in place, as rendered by the server. */
const PART = (active: string, url = '/status/live', id = 'part') =>
  `<div id="${id}" data-live-url="${url}" data-active="${active}">
     <p>old</p>
   </div>`;

/**
 * Returns a shown document holding the given HTML (in its body): by
 * default, jsdom's documents are hidden.
 */
function page(html: string): Document {
  return new JSDOM(`<body>${html}</body>`, { pretendToBeVisual: true }).window
    .document;
}

const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), {
    status,
    headers: { 'Content-Type': 'application/json' },
  });

/** Lets pending requests, and the handling of their replies, finish. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 0));

/** A reply that comes only once resolved, as from a slow server. */
function later() {
  let resolve!: (reply: Response) => void;
  const reply = new Promise<Response>((r) => {
    resolve = r;
  });
  return { reply, resolve };
}

/**
 * Fakes for the updates of a page: `answers` gives the replies to the
 * requests in order (an Error is a failed request), and `step` runs the
 * updates scheduled so far, waiting for their replies to be handled.
 * Each request takes the next of `latencies` (in milliseconds) on the
 * fake clock, by default one for which the updates keep their first
 * interval.
 */
function harness(
  html: string,
  answers: (Response | Error | Promise<Response>)[],
  latencies: number[] = [],
) {
  const doc = page(html);
  let clock = 0;
  const sent: string[] = [];
  const delays: number[] = [];
  const notes: [string, ToastKind][] = [];
  let scheduled: (() => void)[] = [];
  const fetch = (url: string) => {
    sent.push(url);
    clock += latencies.shift() ?? UPDATE_INTERVAL / 10;
    const answer = answers.shift() ?? new Error('no more answers');
    return answer instanceof Error
      ? Promise.reject(answer)
      : Promise.resolve(answer);
  };
  const env: LiveUpdatesEnv = {
    request: {
      fetch: fetch as typeof globalThis.fetch,
      pageUrl: 'https://cory.example/status',
    },
    schedule: (fn, ms) => {
      scheduled.push(fn);
      delays.push(ms);
    },
    notify: (text, kind) => notes.push([text, kind]),
    now: () => clock,
  };
  const step = async () => {
    const fns = scheduled;
    assert.ok(fns.length > 0, 'an update is scheduled');
    scheduled = [];
    fns.forEach((fn) => fn());
    await settle();
  };
  return {
    doc,
    env,
    sent,
    delays,
    notes,
    step,
    part: (id = 'part') => doc.getElementById(id)!,
    scheduled: () => scheduled.length,
  };
}

describe('retryInterval', () => {
  it('doubles with each failure', () => {
    assert.equal(retryInterval(1), 2 * UPDATE_INTERVAL);
    assert.equal(retryInterval(2), 4 * UPDATE_INTERVAL);
  });
  it('is capped', () => {
    assert.equal(retryInterval(100), MAX_RETRY_INTERVAL);
  });
});

describe('updateInterval', () => {
  it('is ten times the latency', () => {
    assert.equal(updateInterval(150), 1500);
  });
  it('is bounded', () => {
    assert.equal(updateInterval(5), MIN_UPDATE_INTERVAL);
    assert.equal(updateInterval(5000), MAX_UPDATE_INTERVAL);
  });
});

describe('smoothLatency', () => {
  it('starts with the first latency', () => {
    assert.equal(smoothLatency(undefined, 300), 300);
  });
  it('averages with the previous one', () => {
    assert.equal(smoothLatency(100, 300), 200);
  });
  it('bounds the measured one by the one giving the longest wait', () => {
    const longest = MAX_UPDATE_INTERVAL / LATENCY_FACTOR;
    assert.equal(smoothLatency(undefined, 20000), longest);
    assert.equal(smoothLatency(20, 20000), (20 + longest) / 2);
    assert.equal(smoothLatency(undefined, -5), 0);
  });
});

describe('setupLiveUpdates', () => {
  it('does nothing without parts to update', () => {
    const h = harness('<p>other page</p>', []);
    assert.equal(setupLiveUpdates(h.doc, h.env), 0);
    assert.equal(h.scheduled(), 0);
  });
  it('does nothing for parts that no longer change', () => {
    const h = harness(PART('false'), []);
    assert.equal(setupLiveUpdates(h.doc, h.env), 0);
    assert.equal(h.scheduled(), 0);
  });
  it('does nothing for parts without a URL', () => {
    const h = harness(PART('true', ''), []);
    assert.equal(setupLiveUpdates(h.doc, h.env), 0);
  });
  it('updates each changing part', async () => {
    const h = harness(
      PART('true', '/a', 'a') +
        PART('false', '/b', 'b') +
        PART('true', '/c', 'c'),
      [json({ html: 'A', active: false }), json({ html: 'C', active: false })],
    );
    assert.equal(setupLiveUpdates(h.doc, h.env), 2);
    await h.step();
    assert.deepEqual(h.sent, ['/a', '/c']);
    assert.equal(h.part('a').innerHTML, 'A');
    assert.match(h.part('b').innerHTML, /old/);
    assert.equal(h.part('c').innerHTML, 'C');
  });
});

describe('startLiveUpdates', () => {
  it('replaces the part until it no longer changes', async () => {
    const h = harness(PART('true'), [
      json({ html: '<p>first</p>', active: true }),
      json({ html: '<p>done</p>', active: false }),
    ]);
    assert.equal(startLiveUpdates(h.part(), h.env), true);
    await h.step();
    assert.equal(h.part().innerHTML, '<p>first</p>');
    assert.equal(h.part().getAttribute('data-active'), 'true');
    await h.step();
    assert.equal(h.part().innerHTML, '<p>done</p>');
    assert.equal(h.part().getAttribute('data-active'), 'false');
    assert.equal(h.scheduled(), 0);
    assert.deepEqual(h.sent, ['/status/live', '/status/live']);
    assert.deepEqual(h.delays, [UPDATE_INTERVAL, UPDATE_INTERVAL]);
  });
  it("follows the server's latency", async () => {
    const h = harness(
      PART('true'),
      [
        json({ html: '1', active: true }),
        json({ html: '2', active: true }),
        json({ html: '3', active: true }),
      ],
      [20, 20000, 20],
    );
    startLiveUpdates(h.part(), h.env);
    await h.step();
    await h.step();
    await h.step();
    assert.deepEqual(h.delays, [
      UPDATE_INTERVAL,
      // A fast server: asked as often as allowed.
      MIN_UPDATE_INTERVAL,
      // A stalled reply, counted as 1000 ms: (20 + 1000) / 2 = 510 ms.
      5100,
      // Fast again: (510 + 20) / 2 = 265 ms.
      2650,
    ]);
  });
  it('updates a part only once at a time', () => {
    const h = harness(PART('true'), []);
    assert.equal(startLiveUpdates(h.part(), h.env), true);
    assert.equal(startLiveUpdates(h.part(), h.env), false);
    assert.equal(h.scheduled(), 1);
  });
  it('waits longer after failures, and keeps the part', async (t: TestContext) => {
    const errors = t.mock.method(console, 'error', () => {});
    const h = harness(PART('true'), [
      new Error('down'),
      json({}, 500),
      json({ html: '<p>back</p>', active: true }),
    ]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    await h.step();
    assert.match(h.part().innerHTML, /old/);
    await h.step();
    assert.equal(h.part().innerHTML, '<p>back</p>');
    assert.deepEqual(h.delays, [
      UPDATE_INTERVAL,
      retryInterval(1),
      retryInterval(2),
      // Back to normal after a success.
      UPDATE_INTERVAL,
    ]);
    assert.deepEqual(h.notes, []);
    // The failures are logged.
    assert.equal(errors.mock.callCount(), 2);
  });
  it('stops on a broken reply, and can start again', async (t: TestContext) => {
    const errors = t.mock.method(console, 'error', () => {});
    const h = harness(PART('true'), [
      json({ nothing: 'here' }),
      json({ html: 'again', active: false }),
    ]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    assert.match(h.part().innerHTML, /old/);
    assert.equal(h.scheduled(), 0);
    assert.equal(errors.mock.callCount(), 1);
    // No longer being updated, so it can be updated again.
    assert.equal(startLiveUpdates(h.part(), h.env), true);
    await h.step();
    assert.equal(h.part().innerHTML, 'again');
  });
  it('tells the console without notifications', async (t: TestContext) => {
    const warnings = t.mock.method(console, 'warn', () => {});
    const h = harness(PART('true'), [json({}, 401)]);
    startLiveUpdates(h.part(), { ...h.env, notify: undefined });
    await h.step();
    assert.deepEqual(warnings.mock.calls[0]?.arguments, [
      SESSION_EXPIRED_MESSAGE,
    ]);
  });
  it('stops, saying so once, when the session has expired', async () => {
    const h = harness(PART('true', '/a', 'a') + PART('true', '/b', 'b'), [
      json({}, 401),
      json({}, 401),
    ]);
    setupLiveUpdates(h.doc, h.env);
    await h.step();
    assert.match(h.part('a').innerHTML, /old/);
    assert.equal(h.scheduled(), 0);
    assert.deepEqual(h.notes, [[SESSION_EXPIRED_MESSAGE, 'warning']]);
  });
  it('says so again when the session expires once more', async () => {
    const h = harness(PART('true'), [
      json({}, 401),
      json({ html: 'back', active: true }),
      json({}, 401),
    ]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    // E.g. logged in again in another tab, then a new rescan.
    startLiveUpdates(h.part(), h.env);
    await h.step();
    assert.equal(h.part().innerHTML, 'back');
    await h.step();
    assert.deepEqual(h.notes, [
      [SESSION_EXPIRED_MESSAGE, 'warning'],
      [SESSION_EXPIRED_MESSAGE, 'warning'],
    ]);
  });
  it('waits for a hidden page to be shown', async () => {
    const h = harness(PART('true'), [
      json({ html: '<p>shown</p>', active: false }),
    ]);
    let hidden = true;
    Object.defineProperty(h.doc, 'hidden', { get: () => hidden });
    startLiveUpdates(h.part(), h.env);
    await h.step();
    assert.deepEqual(h.sent, []);
    hidden = false;
    h.doc.dispatchEvent(new h.doc.defaultView!.Event('visibilitychange'));
    await settle();
    assert.deepEqual(h.sent, ['/status/live']);
    assert.equal(h.part().innerHTML, '<p>shown</p>');
  });
});

describe('applyLiveUpdate', () => {
  it('rejects updates without HTML', () => {
    const h = harness(PART('true'), []);
    assert.throws(
      () => applyLiveUpdate(h.part(), JSON.parse('{"active":true}'), h.env),
      TypeError,
    );
    assert.match(h.part().innerHTML, /old/);
  });
  it('rejects updates without a boolean activity', () => {
    const h = harness(PART('true'), []);
    for (const active of ['"false"', 'null']) {
      assert.throws(
        () =>
          applyLiveUpdate(
            h.part(),
            JSON.parse(`{"html":"new","active":${active}}`),
            h.env,
          ),
        TypeError,
      );
    }
    assert.match(h.part().innerHTML, /old/);
    assert.equal(h.part().getAttribute('data-active'), 'true');
  });
  it('keeps the shown part when its HTML is the same', () => {
    const h = harness(PART('false'), []);
    applyLiveUpdate(h.part(), { html: '<b>same</b>', active: false }, h.env);
    const shown = h.part().firstChild;
    applyLiveUpdate(h.part(), { html: '<b>same</b>', active: false }, h.env);
    assert.equal(h.part().firstChild, shown);
    applyLiveUpdate(h.part(), { html: '<b>other</b>', active: false }, h.env);
    assert.notEqual(h.part().firstChild, shown);
    assert.equal(h.part().innerHTML, '<b>other</b>');
  });
  it('shows a part that no longer changes', () => {
    const h = harness(PART('true'), []);
    applyLiveUpdate(h.part(), { html: 'new', active: false }, h.env);
    assert.equal(h.part().innerHTML, 'new');
    assert.equal(h.part().getAttribute('data-active'), 'false');
    assert.equal(h.scheduled(), 0);
  });
  it('starts updating a part that changes again', async () => {
    const h = harness(PART('false'), [json({ html: 'later', active: false })]);
    applyLiveUpdate(h.part(), { html: 'now', active: true }, h.env);
    assert.equal(h.part().innerHTML, 'now');
    await h.step();
    assert.equal(h.part().innerHTML, 'later');
  });
});

// E.g. a rescan started while an update of the rescan button was under
// way: the rescan's reply shows the rescan, and the update's reply, which
// can come later, may be from before it.
describe('dropUpdatesUnderWay', () => {
  it('drops the reply under way, and goes on updating', async () => {
    const slow = later();
    const h = harness(PART('true'), [
      slow.reply,
      json({ html: 'newer', active: false }),
    ]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    assert.equal(h.sent.length, 1);
    applyLiveUpdate(h.part(), { html: 'rescan', active: true }, h.env);
    dropUpdatesUnderWay(h.part());
    slow.resolve(json({ html: 'older', active: false }));
    await settle();
    assert.equal(h.part().innerHTML, 'rescan');
    assert.equal(h.part().getAttribute('data-active'), 'true');
    // Still followed, by this one update loop.
    assert.equal(h.scheduled(), 1);
    await h.step();
    assert.equal(h.part().innerHTML, 'newer');
    assert.equal(h.scheduled(), 0);
  });
  it('stops if the part no longer changes', async () => {
    const slow = later();
    const h = harness(PART('true'), [slow.reply]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    applyLiveUpdate(h.part(), { html: 'done', active: false }, h.env);
    dropUpdatesUnderWay(h.part());
    slow.resolve(json({ html: 'older', active: true }));
    await settle();
    assert.equal(h.part().innerHTML, 'done');
    assert.equal(h.part().getAttribute('data-active'), 'false');
    assert.equal(h.scheduled(), 0);
    // And can start again.
    h.part().setAttribute('data-active', 'true');
    assert.equal(startLiveUpdates(h.part(), h.env), true);
  });
  it('drops a failure under way, without telling', async (t: TestContext) => {
    const error = t.mock.method(console, 'error', () => {});
    const slow = later();
    const h = harness(PART('true'), [slow.reply]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    applyLiveUpdate(h.part(), { html: 'rescan', active: true }, h.env);
    dropUpdatesUnderWay(h.part());
    slow.resolve(json({}, 500));
    await settle();
    assert.equal(error.mock.callCount(), 0);
    assert.equal(h.part().innerHTML, 'rescan');
    // Asked again after the usual wait, not after a failure's.
    assert.deepEqual(h.delays, [UPDATE_INTERVAL, UPDATE_INTERVAL]);
  });
  // E.g. logged in again in another tab, then a rescan started here,
  // while an update asked for with the old session was under way.
  it('drops an expired session under way, without telling', async () => {
    const slow = later();
    const h = harness(PART('true'), [slow.reply]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    applyLiveUpdate(h.part(), { html: 'rescan', active: true }, h.env);
    dropUpdatesUnderWay(h.part());
    slow.resolve(json({}, 401));
    await settle();
    assert.deepEqual(h.notes, []);
    assert.equal(h.part().innerHTML, 'rescan');
    assert.equal(h.scheduled(), 1);
  });
  it('stops after a failure under way if the part no longer changes', async () => {
    const slow = later();
    const h = harness(PART('true'), [slow.reply]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    applyLiveUpdate(h.part(), { html: 'done', active: false }, h.env);
    dropUpdatesUnderWay(h.part());
    slow.resolve(json({}, 401));
    await settle();
    assert.deepEqual(h.notes, []);
    assert.equal(h.scheduled(), 0);
    h.part().setAttribute('data-active', 'true');
    assert.equal(startLiveUpdates(h.part(), h.env), true);
  });
  it('only drops the reply under way', async () => {
    const h = harness(PART('true'), [json({ html: 'later', active: false })]);
    startLiveUpdates(h.part(), h.env);
    dropUpdatesUnderWay(h.part());
    await h.step();
    assert.equal(h.part().innerHTML, 'later');
  });
});

describe('applyLiveUpdate, while an update is under way', () => {
  // E.g. the viewer's image information, which may be older.
  it('keeps the reply under way', async () => {
    const slow = later();
    const h = harness(PART('true'), [slow.reply]);
    startLiveUpdates(h.part(), h.env);
    await h.step();
    applyLiveUpdate(h.part(), { html: 'info', active: false }, h.env);
    slow.resolve(json({ html: 'newer', active: true }));
    await settle();
    assert.equal(h.part().innerHTML, 'newer');
    assert.equal(h.scheduled(), 1);
  });
});

describe('a scheduled update', () => {
  it('asks for nothing once the part is shown as no longer changing', async () => {
    const h = harness(PART('true'), []);
    startLiveUpdates(h.part(), h.env);
    applyLiveUpdate(h.part(), { html: 'done', active: false }, h.env);
    await h.step();
    assert.equal(h.sent.length, 0);
    assert.equal(h.scheduled(), 0);
    assert.equal(h.part().innerHTML, 'done');
    // And can start again.
    h.part().setAttribute('data-active', 'true');
    assert.equal(startLiveUpdates(h.part(), h.env), true);
  });
});
