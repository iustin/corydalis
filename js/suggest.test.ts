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

import {
  EDGE_MARGIN_PX,
  MOST_REMEMBERED,
  type SuggestEnv,
  TYPING_PAUSE_MS,
  setupSearchSuggestions,
  suggestInBox,
} from './suggest.ts';

const PAGE_URL = 'https://cory.example/folder/a';

/** The navigation bar's search box, in a group with its button. */
const NAVBAR = `
  <nav><form action="/search">
    <div class="input-group">
      <input type="text" name="q" id="entry"
        data-suggest-url="/search/complete">
      <button type="submit">Go</button>
    </div>
  </form></nav>`;

/** The home page's search box, with the link under it. */
const HOME = `
  <form action="/search" id="home">
    <input type="text" name="q" id="home-entry"
      data-suggest-url="/search/complete">
    <a href="/search/help">How to write a search</a>
  </form>`;

/** A row of a list, as the server writes it. */
const row = (writes: string, field: string) =>
  `<li role="option" data-writes="${writes}">` +
  `<span class="suggestion-field">${field}</span></li>`;

/** A list of suggestions, as the server writes it. */
const list = (...rows: string[]) =>
  '<ul class="search-suggestions" role="listbox"' +
  ` aria-label="Suggestions for the search">${rows.join('')}</ul>`;

const PLACES = list(
  row('city=Kyoto ', 'city'),
  row('city=Kyiv ', 'city'),
  row('country=Kyrgyzstan ', 'country'),
);
const FIELDS = list(row('country:', 'country:'), row('county:', 'county:'));
const COUNTRIES = list(row('country=Japan ', 'country'));

/** Lets pending requests, and the handling of their replies, finish. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 0));

/** A request that the fake server has not answered yet. */
type Waiting = {
  url: string;
  /** The text that suggestions are asked for. */
  text: string | null;
  init: RequestInit;
  answer: (reply: Response | Error) => void;
};

/**
 * A page with its search boxes set up, with a fake server and a fake
 * timer. A request waits until the test answers it (`answer`). A
 * stopped request fails, as the browser's does; with `stoppable` off it
 * does not, as when the answer was already on its way. The typing only
 * pauses when the test says so (`pause`).
 */
function harness(html: string = NAVBAR, stoppable = true) {
  const dom = new JSDOM(`<body>${html}</body>`, {
    url: PAGE_URL,
    pretendToBeVisual: true,
  });
  const win = dom.window;
  const doc = win.document;
  // jsdom has no layout, so it leaves this out.
  const scrolled: string[] = [];
  const scrolledHow: unknown[] = [];
  win.Element.prototype.scrollIntoView = function (
    this: Element,
    how?: boolean | ScrollIntoViewOptions,
  ) {
    scrolled.push(this.id);
    scrolledHow.push(how);
  };

  const sent: Waiting[] = [];
  const waiting: Waiting[] = [];
  const fetch = (url: string, init: RequestInit = {}) =>
    new Promise<Response>((resolve, reject) => {
      const request: Waiting = {
        url,
        text: new URL(url).searchParams.get('q'),
        init,
        answer: (reply) => {
          waiting.splice(waiting.indexOf(request), 1);
          if (reply instanceof Error) reject(reply);
          else resolve(reply);
        },
      };
      if (stoppable) {
        init.signal?.addEventListener('abort', () =>
          request.answer(new win.DOMException('stopped', 'AbortError')),
        );
      }
      sent.push(request);
      waiting.push(request);
    });

  const pauses: { fn: () => void; ms: number; cancelled: boolean }[] = [];
  const env: SuggestEnv = {
    request: { fetch: fetch as typeof globalThis.fetch, pageUrl: PAGE_URL },
    schedule: (fn, ms) => {
      const waitingPause = { fn, ms, cancelled: false };
      pauses.push(waitingPause);
      return () => {
        waitingPause.cancelled = true;
      };
    },
  };
  const boxes = setupSearchSuggestions(env, doc);
  const input = doc.querySelector<HTMLInputElement>('input[name=q]')!;

  return {
    doc,
    win,
    boxes,
    input,
    sent,
    waiting,
    pauses,
    scrolled,
    scrolledHow,
    /** The texts asked of the server so far. */
    asked: () => sent.map((request) => request.text),
    /** Types a text into a box: the whole text, the caret at its end. */
    type(text: string, box: HTMLInputElement = input) {
      box.focus();
      box.value = text;
      box.setSelectionRange(text.length, text.length);
      box.dispatchEvent(new win.Event('input', { bubbles: true }));
    },
    /** The typing pauses: the request that waited for it is sent. */
    pause() {
      const last = pauses[pauses.length - 1];
      assert.ok(pauses.length > 0 && !last.cancelled, 'nothing waits');
      last.cancelled = true;
      last.fn();
    },
    /**
     * Answers the oldest request that waits, with a list or otherwise,
     * and lets it be shown.
     */
    async answer(reply: string | Response | Error) {
      assert.ok(waiting.length > 0, 'no request waits');
      waiting[0].answer(
        typeof reply === 'string' ? Response.json({ html: reply }) : reply,
      );
      await settle();
    },
    /** Types a text, lets the typing pause and answers the request. */
    async typeFor(text: string, reply: string, box?: HTMLInputElement) {
      this.type(text, box);
      this.pause();
      await this.answer(reply);
    },
    /** Presses a key in a box; returns whether its default was prevented. */
    key(key: string, more: KeyboardEventInit = {}, box = input): boolean {
      const event = new win.KeyboardEvent('keydown', {
        key,
        bubbles: true,
        cancelable: true,
        ...more,
      });
      box.dispatchEvent(event);
      return event.defaultPrevented;
    },
    /** An event of the mouse; returns whether its default was prevented. */
    mouse(type: string, on: Element): boolean {
      const event = new win.MouseEvent(type, {
        bubbles: true,
        cancelable: true,
      });
      on.dispatchEvent(event);
      return event.defaultPrevented;
    },
    /** The shown list of a box, if any. */
    shown: (box: HTMLInputElement = input) =>
      doc.getElementById(box.getAttribute('aria-controls') ?? 'no list'),
    /** What the rows of the shown list write. */
    rows: () =>
      [...doc.querySelectorAll('.search-suggestions-anchor li')].map((li) =>
        li.getAttribute('data-writes'),
      ),
    /** What the active row writes, by what the box says is active. */
    active() {
      const id = input.getAttribute('aria-activedescendant');
      if (id === null) return null;
      const li = doc.getElementById(id);
      assert.ok(li !== null, 'the active row is not in the page');
      assert.equal(li.getAttribute('aria-selected'), 'true');
      return li.getAttribute('data-writes');
    },
  };
}

describe('setupSearchSuggestions', () => {
  it('sets up the marked boxes, and tells how many', () => {
    const h = harness(NAVBAR + HOME + '<input name="q" id="other">');
    assert.equal(h.boxes, 2);
    for (const id of ['entry', 'home-entry']) {
      const box = h.doc.getElementById(id)!;
      assert.equal(box.getAttribute('role'), 'combobox');
      assert.equal(box.getAttribute('aria-autocomplete'), 'list');
      assert.equal(box.getAttribute('aria-expanded'), 'false');
      assert.equal(box.getAttribute('autocomplete'), 'off');
      assert.equal(box.hasAttribute('aria-controls'), false);
    }
    const other = h.doc.getElementById('other')!;
    assert.equal(other.hasAttribute('role'), false);
    assert.equal(other.hasAttribute('autocomplete'), false);
    assert.equal(h.sent.length, 0);
  });

  it('puts the place of the list under the box or under its group', () => {
    const h = harness(NAVBAR + HOME);
    const anchors = h.doc.querySelectorAll('.search-suggestions-anchor');
    assert.equal(anchors.length, 2);
    const group = h.doc.querySelector('.input-group')!;
    assert.equal(group.nextElementSibling, anchors[0]);
    assert.equal(anchors[0].childElementCount, 0);
    // Between the box and the link under it.
    const home = h.doc.getElementById('home-entry')!;
    assert.equal(home.nextElementSibling, anchors[1]);
    assert.equal(anchors[1].nextElementSibling?.tagName, 'A');
  });

  it("defaults to the page's document and to a timer", async (t) => {
    const dom = new JSDOM(`<body>${NAVBAR}</body>`, { url: PAGE_URL });
    const doc = dom.window.document;
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const asked: string[] = [];
    t.mock.method(globalThis, 'fetch', (url: string) => {
      asked.push(url);
      return Promise.resolve(Response.json({ html: PLACES }));
    });
    const global = globalThis as { document?: Document };
    global.document = doc;
    try {
      assert.equal(setupSearchSuggestions(), 1);
      const input = doc.querySelector('input')!;
      input.focus();
      input.value = 'ky';
      input.dispatchEvent(new dom.window.Event('input'));
      t.mock.timers.tick(TYPING_PAUSE_MS - 1);
      assert.deepEqual(asked, []);
      t.mock.timers.tick(1);
      assert.deepEqual(asked, ['https://cory.example/search/complete?q=ky']);
      // A letter before the pause is over cancels the timer.
      input.value = 'kyo';
      input.dispatchEvent(new dom.window.Event('input'));
      input.value = 'kyot';
      input.dispatchEvent(new dom.window.Event('input'));
      t.mock.timers.tick(TYPING_PAUSE_MS);
      assert.deepEqual(asked.slice(1), [
        'https://cory.example/search/complete?q=kyot',
      ]);
    } finally {
      delete global.document;
    }
  });
});

describe('suggestInBox', () => {
  it('refuses a box without the address of the lists', () => {
    const doc = new JSDOM('<input id="plain">').window.document;
    const input = doc.querySelector('input')!;
    assert.throws(() => suggestInBox(input, 'x'), TypeError);
    assert.equal(input.hasAttribute('role'), false);
  });

  it('refuses a box with an empty address', () => {
    const doc = new JSDOM('<input data-suggest-url="">').window.document;
    const input = doc.querySelector('input')!;
    assert.throws(() => suggestInBox(input, 'x'), TypeError);
    assert.equal(input.hasAttribute('role'), false);
  });
});

describe('asking for suggestions', () => {
  it('asks when the typing pauses, for the text up to the caret', () => {
    const h = harness();
    h.type('year:2018 ky');
    assert.equal(h.sent.length, 0);
    assert.deepEqual(
      h.pauses.map((p) => p.ms),
      [TYPING_PAUSE_MS],
    );
    h.pause();
    assert.deepEqual(h.asked(), ['year:2018 ky']);
    const { init } = h.sent[0];
    assert.equal(init.method, 'GET');
    assert.equal(
      (init.headers as Record<string, string>).Accept,
      'application/json',
    );
  });

  it('asks the address that the box gives, with the text encoded', () => {
    const h = harness(
      '<input name="q" data-suggest-url="/base/search/complete?x=1">',
    );
    h.type('a b&c=ü');
    h.pause();
    assert.deepEqual(h.asked(), ['a b&c=ü']);
    assert.equal(
      h.sent[0].url,
      'https://cory.example/base/search/complete?x=1&q=a+b%26c%3D%C3%BC',
    );
  });

  it('asks once for letters typed without a pause', () => {
    const h = harness();
    h.type('k');
    h.type('ky');
    h.type('kyo');
    // The first letter alone is not asked for.
    assert.deepEqual(
      h.pauses.map((p) => p.cancelled),
      [true, false],
    );
    h.pause();
    assert.deepEqual(h.asked(), ['kyo']);
  });

  it('asks nothing for an empty text or with the caret in a word', () => {
    const h = harness();
    h.type('   ');
    assert.equal(h.pauses.length, 0);
    h.input.value = 'kyoto';
    h.input.setSelectionRange(3, 3);
    h.input.dispatchEvent(new h.win.Event('input'));
    assert.equal(h.pauses.length, 0);
    assert.equal(h.sent.length, 0);
  });

  it('stops the request under way when another letter is typed', async () => {
    const h = harness();
    h.type('ky');
    h.pause();
    const first = h.sent[0];
    h.type('kyo');
    assert.equal(first.init.signal?.aborted, true);
    await settle();
    assert.equal(h.waiting.length, 0);
    h.pause();
    await h.answer(PLACES);
    assert.deepEqual(h.asked(), ['ky', 'kyo']);
    assert.equal(h.rows().length, 3);
  });

  it('does not show an answer that comes after the text changed', async () => {
    const h = harness();
    h.type('ky');
    h.pause();
    // The caret moves, by the mouse, with no event that the box sees.
    h.input.setSelectionRange(1, 1);
    await h.answer(PLACES);
    assert.equal(h.shown(), null);
    assert.equal(h.input.getAttribute('aria-expanded'), 'false');
  });

  it('drops the answer of a request that was stopped', async () => {
    const h = harness(NAVBAR, false);
    h.type('ky');
    h.pause();
    h.type('kyo');
    h.pause();
    assert.equal(h.sent[0].init.signal?.aborted, true);
    // The answer for "ky" comes all the same, while "kyo" is asked.
    await h.answer(PLACES);
    assert.equal(h.shown(), null);
    // The request for "kyo" is still the one to stop.
    h.type('kyot');
    assert.equal(h.sent[1].init.signal?.aborted, true);
    // And "ky" was not remembered from the stopped request.
    h.type('ky');
    assert.equal(h.shown(), null);
  });

  it('asks once for a text, however often it is asked for', async () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky';
    // As when the key is held down.
    for (let n = 0; n < 5; n++) {
      assert.equal(h.key('ArrowDown'), true);
    }
    assert.deepEqual(h.asked(), ['ky']);
    assert.equal(h.sent[0].init.signal?.aborted, false);
    await h.answer(PLACES);
    assert.equal(h.rows().length, 3);
    // Once answered, the text is no longer on its way: after Escape,
    // another letter and its deletion, it is remembered.
    h.key('Escape');
    h.type('kyo');
    h.type('ky');
    assert.equal(h.rows().length, 3);
    assert.equal(h.sent.length, 1);
  });

  it('asks nothing while a part of the text is selected', () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'kyo to';
    h.input.setSelectionRange(3, 6);
    h.input.dispatchEvent(new h.win.Event('input'));
    assert.equal(h.pauses.length, 0);
    assert.equal(h.key('ArrowDown'), false);
    assert.equal(h.sent.length, 0);
  });

  it('remembers an answer without rows too', async () => {
    const h = harness();
    await h.typeFor('zz', list());
    await h.typeFor('zzz', list());
    const pauses = h.pauses.length;
    h.type('zz');
    assert.equal(h.pauses.length, pauses);
    assert.equal(h.sent.length, 2);
  });

  it('remembers an answer that came too late to be shown', async () => {
    const h = harness();
    h.type('ky');
    h.pause();
    h.input.setSelectionRange(1, 1);
    await h.answer(PLACES);
    assert.equal(h.shown(), null);
    // Typed again, the text needs no request.
    h.type('ky');
    assert.equal(h.rows().length, 3);
    assert.equal(h.sent.length, 1);
  });

  for (const [what, reply] of [
    ['the request fails', new TypeError('Failed to fetch')],
    ['the session has ended', new Response('no', { status: 401 })],
    ['the reply is a page', new Response(`<html>${PLACES}</html>`)],
    ['the reply has no list', Response.json({ list: PLACES })],
  ] as const) {
    it(`shows no list when ${what}, and logs it`, async (t) => {
      const warn = t.mock.method(console, 'warn', () => {});
      const h = harness();
      await h.typeFor('ky', PLACES);
      h.type('kyo');
      h.pause();
      await h.answer(reply);
      assert.equal(h.shown(), null);
      assert.equal(h.rows().length, 0);
      assert.equal(warn.mock.callCount(), 1);
      // The failure is not remembered: the text is asked again.
      h.type('ky');
      h.type('kyo');
      h.pause();
      assert.deepEqual(h.asked(), ['ky', 'kyo', 'kyo']);
    });
  }

  it('asks again for a text whose request failed', async (t) => {
    t.mock.method(console, 'warn', () => {});
    const h = harness();
    h.type('kyo');
    h.pause();
    await h.answer(new TypeError('Failed to fetch'));
    // The failed request is no longer under way: the key asks anew.
    assert.equal(h.key('ArrowDown'), true);
    assert.deepEqual(h.asked(), ['kyo', 'kyo']);
  });

  it('logs nothing for a request that was stopped', async (t) => {
    const warn = t.mock.method(console, 'warn', () => {});
    const h = harness();
    h.type('ky');
    h.pause();
    h.type('kyo');
    await settle();
    assert.equal(warn.mock.callCount(), 0);
  });

  it('answers a text that comes again without asking', async () => {
    const h = harness();
    await h.typeFor('co', FIELDS);
    await h.typeFor('cou', list(row('country:', 'country:')));
    assert.equal(h.rows().length, 1);
    const pauses = h.pauses.length;
    h.type('co');
    assert.equal(h.rows().length, 2);
    assert.equal(h.pauses.length, pauses);
    assert.deepEqual(h.asked(), ['co', 'cou']);
  });

  it(`remembers ${MOST_REMEMBERED} answers, then asks again`, async () => {
    const h = harness();
    await h.typeFor('first', PLACES);
    for (let n = 1; n < MOST_REMEMBERED; n++) {
      await h.typeFor(`text ${n}`, FIELDS);
    }
    h.type('first');
    assert.equal(h.rows().length, 3);
    assert.equal(h.sent.length, MOST_REMEMBERED);
    // One more answer: the oldest one, of "first", goes.
    await h.typeFor('one more', FIELDS);
    h.type('text 1');
    assert.equal(h.rows().length, 2);
    assert.equal(h.sent.length, MOST_REMEMBERED + 1);
    h.type('first');
    h.pause();
    assert.equal(h.sent.length, MOST_REMEMBERED + 2);
  });
});

describe('the list of suggestions', () => {
  it('is shown under the box, and named for assistive software', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    const shown = h.shown();
    assert.ok(shown !== null);
    assert.equal(shown.id, 'search-suggestions-1-list');
    assert.equal(shown.getAttribute('role'), 'listbox');
    assert.equal(
      shown.parentElement,
      h.doc.querySelector('.search-suggestions-anchor'),
    );
    assert.deepEqual(
      [...shown.children].map((li) => li.id),
      [0, 1, 2].map((n) => `search-suggestions-1-row-${n}`),
    );
    assert.deepEqual(
      [...shown.children].map((li) => li.getAttribute('aria-selected')),
      ['false', 'false', 'false'],
    );
    assert.equal(h.input.getAttribute('aria-expanded'), 'true');
    assert.equal(h.active(), null);
  });

  /**
   * A page whose box is 40px high, `top` px from the top and 100px
   * from the left of a window of 500x600, with lists 200px high (jsdom
   * has no layout).
   */
  function laidOut(top: number) {
    const h = harness();
    const page = h.doc.documentElement;
    Object.defineProperty(page, 'clientWidth', { value: 500 });
    Object.defineProperty(page, 'clientHeight', { value: 600 });
    // Measured in the page: an element outside it has no height.
    Object.defineProperty(h.win.HTMLElement.prototype, 'offsetHeight', {
      get(this: HTMLElement) {
        return this.isConnected ? 200 : 0;
      },
    });
    const anchor = h.doc.querySelector('.search-suggestions-anchor')!;
    const at = (y: number) => () => ({ top: y, left: 100 }) as DOMRect;
    h.input.getBoundingClientRect = at(top);
    anchor.getBoundingClientRect = at(top + 40);
    return h;
  }

  it('opens under a box with room there, and is told the room', async () => {
    const h = laidOut(10);
    await h.typeFor('ky', PLACES);
    const shown = h.shown()!;
    assert.equal(shown.classList.contains('opens-up'), false);
    const told = (name: string) => shown.style.getPropertyValue(name);
    assert.equal(told('--room-width'), `${500 - 100 - EDGE_MARGIN_PX}px`);
    assert.equal(told('--room-height'), `${600 - 50 - EDGE_MARGIN_PX}px`);
    assert.equal(told('--box-height'), '40px');
  });

  it('opens over a box at the end of the window', async () => {
    const h = laidOut(500);
    await h.typeFor('ky', PLACES);
    const shown = h.shown()!;
    assert.equal(shown.classList.contains('opens-up'), true);
    assert.equal(
      shown.style.getPropertyValue('--room-height'),
      `${500 - EDGE_MARGIN_PX}px`,
    );
    // The next list of the same box is placed anew.
    h.input.getBoundingClientRect = () => ({ top: 10, left: 100 }) as DOMRect;
    await h.typeFor('kyo', PLACES);
    assert.equal(h.shown()!.classList.contains('opens-up'), false);
  });

  it('has ids of its own for each box of a page', async () => {
    const h = harness(NAVBAR + HOME);
    const home = h.doc.querySelector<HTMLInputElement>('#home-entry')!;
    await h.typeFor('ky', PLACES);
    // Typing into the second box takes the focus from the first, which
    // closes its list. So the first list is kept as HTML here, to
    // compare the two.
    const first = h.shown()!.outerHTML;
    await h.typeFor('ky', PLACES, home);
    assert.equal(h.shown(), null);
    const second = h.shown(home)!;
    assert.equal(second.id, 'search-suggestions-2-list');
    assert.equal(second.children[0].id, 'search-suggestions-2-row-0');
    assert.equal(
      second.outerHTML,
      first.replace(/search-suggestions-1-/g, 'search-suggestions-2-'),
    );
    assert.equal(second.parentElement?.previousElementSibling, home);
  });

  it('is replaced by the list for the new text', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    await h.typeFor('kyo', list(row('city=Kyoto ', 'city')));
    assert.deepEqual(h.rows(), ['city=Kyoto ']);
    assert.equal(
      h.doc.querySelectorAll('.search-suggestions-anchor ul').length,
      1,
    );
  });

  it('stays while the list for the new text is asked for', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.type('kyo');
    assert.equal(h.rows().length, 3);
    assert.equal(h.input.getAttribute('aria-expanded'), 'true');
    h.pause();
    assert.equal(h.rows().length, 3);
  });

  for (const [what, answer] of [
    ['a list without rows', list()],
    ['an empty answer', ''],
    ['an answer that is no list', '<p>Log in</p><li role="option">x</li>'],
    [
      'a list that is no list box',
      '<ul><li role="option" data-writes="x">x</li></ul>',
    ],
    ['rows that write nothing', list('<li role="option">country</li>')],
  ]) {
    it(`goes for ${what}`, async () => {
      const h = harness();
      await h.typeFor('ky', PLACES);
      await h.typeFor('kyx', answer);
      assert.equal(h.shown(), null);
      assert.equal(h.rows().length, 0);
      assert.equal(h.input.getAttribute('aria-expanded'), 'false');
      assert.equal(h.input.hasAttribute('aria-controls'), false);
    });
  }

  it('goes when the text is deleted', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.type('');
    assert.equal(h.shown(), null);
  });

  it('goes, with the request under way, when the box is left', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    h.type('kyo');
    h.pause();
    h.input.blur();
    assert.equal(h.rows().length, 0);
    assert.equal(h.input.getAttribute('aria-expanded'), 'false');
    assert.equal(h.input.hasAttribute('aria-activedescendant'), false);
    assert.equal(h.sent[1].init.signal?.aborted, true);
  });

  it('is not asked for after the box is left before the pause', () => {
    const h = harness();
    h.type('ky');
    h.input.blur();
    assert.deepEqual(
      h.pauses.map((p) => p.cancelled),
      [true],
    );
  });
});

describe('the keys of a search box', () => {
  it('go down and up the rows, round the ends', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    assert.equal(h.key('ArrowDown'), true);
    assert.equal(h.active(), 'city=Kyoto ');
    h.key('ArrowDown');
    assert.equal(h.active(), 'city=Kyiv ');
    h.key('ArrowDown');
    h.key('ArrowDown');
    assert.equal(h.active(), 'city=Kyoto ');
    assert.equal(h.key('ArrowUp'), true);
    assert.equal(h.active(), 'country=Kyrgyzstan ');
    // Only the active row is marked.
    assert.equal(h.doc.querySelectorAll('[aria-selected=true]').length, 1);
    // Each one was scrolled to, and no further than needed.
    assert.deepEqual(
      h.scrolled,
      [0, 1, 2, 0, 2].map((n) => `search-suggestions-1-row-${n}`),
    );
    assert.deepEqual(
      h.scrolledHow,
      h.scrolled.map(() => ({ block: 'nearest' })),
    );
  });

  it('start at the last row with the key up', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowUp');
    assert.equal(h.active(), 'country=Kyrgyzstan ');
  });

  it('write a value with Enter, and ask nothing after it', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    assert.equal(h.key('Enter'), true);
    assert.equal(h.input.value, 'city=Kyoto ');
    assert.equal(h.shown(), null);
    // The term is finished: the server suggests nothing after it.
    assert.deepEqual(h.asked(), ['ky']);
    assert.equal(h.pauses.length, 1);
    // The next Enter runs the search.
    assert.equal(h.key('Enter'), false);
  });

  it('write a field with Enter, and ask for its values at once', async () => {
    const h = harness();
    await h.typeFor(
      'year:2018 co',
      list(row('year:2018 country:', 'country:')),
    );
    h.key('ArrowDown');
    assert.equal(h.key('Enter'), true);
    assert.equal(h.input.value, 'year:2018 country:');
    assert.equal(h.input.selectionStart, 18);
    assert.equal(h.input.selectionEnd, 18);
    assert.equal(h.doc.activeElement, h.input);
    // The list goes, and the next one is asked for without a pause.
    assert.equal(h.shown(), null);
    assert.equal(h.pauses.length, 1);
    assert.deepEqual(h.asked(), ['year:2018 co', 'year:2018 country:']);
    await h.answer(COUNTRIES);
    assert.deepEqual(h.rows(), ['country=Japan ']);
    assert.equal(h.active(), null);
  });

  it('keep the text behind the caret when a row is written', async () => {
    const h = harness();
    h.input.focus();
    h.input.value = '(ky) 2018';
    h.input.setSelectionRange(3, 3);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.pause();
    assert.deepEqual(h.asked(), ['(ky']);
    await h.answer(list(row('(city=Kyoto ', 'city')));
    h.key('ArrowDown');
    h.key('Enter');
    assert.equal(h.input.value, '(city=Kyoto ) 2018');
    assert.equal(h.input.selectionStart, 12);
  });

  it('leave Enter to the form when no row is active', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    assert.equal(h.key('Enter'), false);
    assert.equal(h.input.value, 'ky');
    assert.equal(h.shown(), null);
  });

  it('leave Enter to the form after the caret has moved', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    // Moved by the mouse, with no event that the box sees.
    h.input.setSelectionRange(1, 1);
    assert.equal(h.key('Enter'), false);
    assert.equal(h.input.value, 'ky');
    assert.equal(h.shown(), null);
  });

  it('leave Enter to the form before a list is there, and ask no more', () => {
    const h = harness();
    h.type('ky');
    assert.equal(h.key('Enter'), false);
    assert.deepEqual(
      h.pauses.map((p) => p.cancelled),
      [true],
    );
  });

  it('stop the request under way with Enter', () => {
    const h = harness();
    h.type('ky');
    h.pause();
    assert.equal(h.key('Enter'), false);
    assert.equal(h.sent[0].init.signal?.aborted, true);
  });

  it('close the list with Escape', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    assert.equal(h.key('Escape'), true);
    assert.equal(h.shown(), null);
    assert.equal(h.input.hasAttribute('aria-activedescendant'), false);
    assert.equal(h.input.value, 'ky');
    // Without a list, the box leaves Escape alone.
    assert.equal(h.key('Escape'), false);
  });

  it('stop a list that is asked for with Escape', async () => {
    const h = harness();
    h.type('ky');
    assert.equal(h.key('Escape'), false);
    assert.equal(h.pauses[0].cancelled, true);
    h.type('kyo');
    h.pause();
    h.key('Escape');
    assert.equal(h.sent[0].init.signal?.aborted, true);
    await settle();
    assert.equal(h.shown(), null);
  });

  it('open the list again with the key down, without a pause', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('Escape');
    // Remembered, so it is there at once.
    assert.equal(h.key('ArrowDown'), true);
    assert.equal(h.rows().length, 3);
    assert.equal(h.active(), null);
    assert.equal(h.sent.length, 1);
  });

  it('ask at once with the key down when there is no list', async () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky';
    assert.equal(h.key('ArrowDown'), true);
    assert.equal(h.pauses.length, 0);
    assert.deepEqual(h.asked(), ['ky']);
    await h.answer(PLACES);
    assert.equal(h.rows().length, 3);
  });

  it('leave the key up, and the key down in an empty box, alone', () => {
    const h = harness();
    h.input.focus();
    assert.equal(h.key('ArrowDown'), false);
    h.input.value = 'ky';
    assert.equal(h.key('ArrowUp'), false);
    assert.equal(h.sent.length, 0);
  });

  for (const more of [
    { altKey: true },
    { ctrlKey: true },
    { metaKey: true },
    { shiftKey: true },
    { isComposing: true },
  ]) {
    it(`leave a key with ${Object.keys(more)[0]} alone`, async () => {
      const h = harness();
      await h.typeFor('ky', PLACES);
      assert.equal(h.key('ArrowDown', more), false);
      assert.equal(h.active(), null);
      h.key('ArrowDown');
      assert.equal(h.key('Enter', more), false);
      assert.equal(h.input.value, 'ky');
      assert.equal(h.key('Escape', more), false);
      assert.equal(h.rows().length, 3);
    });
  }

  it('leave other keys alone', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    assert.equal(h.key('Tab'), false);
    assert.equal(h.key('a'), false);
    assert.equal(h.active(), 'city=Kyoto ');
  });
});

describe('a list that is no longer for the text up to the caret', () => {
  /** The list of "ky" with a row active, then one more letter. */
  async function withOlderList() {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    h.type('kyi');
    return h;
  }

  it('stays, with no active row', async () => {
    const h = await withOlderList();
    assert.equal(h.rows().length, 3);
    assert.equal(h.active(), null);
    assert.equal(h.doc.querySelectorAll('[aria-selected=true]').length, 0);
  });

  it('leaves Enter to the form', async () => {
    const h = await withOlderList();
    assert.equal(h.key('Enter'), false);
    assert.equal(h.input.value, 'kyi');
  });

  it('writes nothing on a click', async () => {
    const h = await withOlderList();
    h.mouse('click', h.shown()!.children[0]);
    assert.equal(h.input.value, 'kyi');
    h.mouse('mousemove', h.shown()!.children[0]);
    assert.equal(h.active(), null);
  });

  it('closes with Escape, which also stops its replacement', async () => {
    const h = await withOlderList();
    assert.equal(h.key('Escape'), true);
    assert.equal(h.shown(), null);
    assert.equal(h.pauses[1].cancelled, true);
  });

  it('closes on Enter while a part of the text is selected', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    h.input.setSelectionRange(0, 2);
    assert.equal(h.key('Enter'), false);
    assert.equal(h.input.value, 'ky');
    assert.equal(h.shown(), null);
  });

  it('closes on an arrow key when the caret is in a word', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    // Moved by the mouse, with no event that the box sees.
    h.input.setSelectionRange(1, 1);
    assert.equal(h.key('ArrowDown'), false);
    assert.equal(h.shown(), null);
    assert.equal(h.sent.length, 1);
  });

  for (const key of ['ArrowDown', 'ArrowUp']) {
    it(`is replaced at once with ${key}, with no active row`, async () => {
      const h = await withOlderList();
      assert.equal(h.key(key), true);
      assert.equal(h.active(), null);
      assert.equal(h.pauses[1].cancelled, true);
      assert.deepEqual(h.asked(), ['ky', 'kyi']);
      await h.answer(list(row('city=Kyiv ', 'city')));
      assert.deepEqual(h.rows(), ['city=Kyiv ']);
      h.key(key);
      assert.equal(h.active(), 'city=Kyiv ');
    });
  }
});

describe('the caret of a search box', () => {
  /** The list of "ky" in the text "ky 2018", the caret after "ky". */
  async function inFirstTerm() {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky 2018';
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.pause();
    await h.answer(PLACES);
    assert.equal(h.rows().length, 3);
    return h;
  }
  const moved = ['keyup', 'click', 'select'] as const;

  for (const how of moved) {
    it(`closes the list when a ${how} leaves it inside a word`, async () => {
      const h = await inFirstTerm();
      h.input.setSelectionRange(1, 1);
      h.input.dispatchEvent(new h.win.Event(how));
      assert.equal(h.shown(), null);
      assert.equal(h.pauses.length, 1);
    });

    it(`gets the list of its new place after a ${how}`, async () => {
      const h = await inFirstTerm();
      h.input.setSelectionRange(7, 7);
      h.input.dispatchEvent(new h.win.Event(how));
      // The older list stays until the new one is there.
      assert.equal(h.rows().length, 3);
      h.pause();
      assert.deepEqual(h.asked(), ['ky', 'ky 2018']);
      await h.answer(list(row('ky year:2018 ', 'year')));
      assert.deepEqual(h.rows(), ['ky year:2018 ']);
    });

    it(`shows no row as active after a ${how} moved away`, async () => {
      const h = await inFirstTerm();
      h.key('ArrowDown');
      assert.equal(h.active(), 'city=Kyoto ');
      h.input.setSelectionRange(7, 7);
      h.input.dispatchEvent(new h.win.Event(how));
      // The older list stays until the new one is there, without an
      // active row.
      assert.equal(h.rows().length, 3);
      assert.equal(h.active(), null);
      assert.equal(h.doc.querySelector('[aria-selected=true]'), null);
    });

    it(`keeps the list after a ${how} that leaves it in place`, async () => {
      const h = await inFirstTerm();
      // As when the key that chose a row goes up.
      h.key('ArrowDown');
      h.input.dispatchEvent(new h.win.Event(how));
      assert.equal(h.rows().length, 3);
      assert.equal(h.active(), 'city=Kyoto ');
      assert.equal(h.pauses.length, 1);
    });
  }

  it('asks nothing for a text that it left during the pause', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.type('kyo');
    // Into the word, before the typing has paused: the keyup changes
    // nothing yet.
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('keyup'));
    assert.equal(h.rows().length, 3);
    h.pause();
    // No request for "kyo", and the older list is closed.
    assert.deepEqual(h.asked(), ['ky']);
    assert.equal(h.shown(), null);
    assert.equal(h.pauses.length, 2);
  });

  it('asks for its new place after it moved during the pause', async () => {
    const h = await inFirstTerm();
    // Another letter after "ky", then to the end of the text.
    h.input.value = 'kyo 2018';
    h.input.setSelectionRange(3, 3);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.input.setSelectionRange(8, 8);
    h.pause();
    // "kyo" is not asked for; the end's text is, after a pause.
    assert.deepEqual(h.asked(), ['ky']);
    assert.equal(h.rows().length, 3);
    h.pause();
    assert.deepEqual(h.asked(), ['ky', 'kyo 2018']);
  });

  it('asks nothing after it moved during the pause with no list', () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky 2018';
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.input.setSelectionRange(7, 7);
    h.pause();
    // Moving the caret opens no list when none is shown.
    assert.equal(h.sent.length, 0);
    assert.equal(h.pauses.length, 1);
  });

  it('closes the list when a part of the text is selected', async () => {
    const h = await inFirstTerm();
    // As after a drag that ends outside the box: no click follows.
    h.input.setSelectionRange(0, 2);
    h.input.dispatchEvent(new h.win.Event('select'));
    assert.equal(h.shown(), null);
    assert.equal(h.pauses.length, 1);
  });

  it('is followed after a remembered list replaced a pause', async () => {
    const h = harness();
    await h.typeFor('co', FIELDS);
    // A letter and its deletion, before the typing pauses.
    h.type('cou');
    h.type('co');
    assert.equal(h.rows().length, 2);
    h.input.setSelectionRange(1, 1);
    h.input.dispatchEvent(new h.win.Event('keyup'));
    assert.equal(h.shown(), null);
  });

  it('is followed after a remembered list replaced a request', async () => {
    const h = harness();
    await h.typeFor('co', FIELDS);
    // A letter and its deletion, while the letter's list is asked for.
    h.type('cou');
    h.pause();
    h.type('co');
    await settle();
    assert.equal(h.rows().length, 2);
    h.input.setSelectionRange(1, 1);
    h.input.dispatchEvent(new h.win.Event('keyup'));
    assert.equal(h.shown(), null);
  });

  it('closes an older list after moving while one was asked for', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.type('kyo');
    h.pause();
    // Into the word, before the answer: the keyup changes nothing yet.
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('keyup'));
    assert.equal(h.rows().length, 3);
    // The answer is for a text that is no longer asked: no list is.
    await h.answer(list(row('city=Kyoto ', 'city')));
    assert.equal(h.shown(), null);
    assert.equal(h.input.getAttribute('aria-expanded'), 'false');
  });

  it('gets its new list after moving while a list was asked for', async () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky 2018';
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.pause();
    await h.answer(PLACES);
    // Another letter after "ky", then to the end of the text.
    h.input.value = 'kyo 2018';
    h.input.setSelectionRange(3, 3);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.pause();
    h.input.setSelectionRange(8, 8);
    await h.answer(list(row('city=Kyoto ', 'city')));
    // The answer for "kyo" is not shown, and the end's list is asked.
    assert.equal(h.rows().length, 3);
    h.pause();
    assert.deepEqual(h.asked(), ['ky', 'kyo', 'kyo 2018']);
    await h.answer(list(row('kyo year:2018 ', 'year')));
    assert.deepEqual(h.rows(), ['kyo year:2018 ']);
  });

  it('does not ask twice while a list is asked for', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.type('kyo');
    // The key that typed the letter goes up.
    h.input.dispatchEvent(new h.win.Event('keyup'));
    assert.deepEqual(
      h.pauses.map((p) => p.cancelled),
      [true, false],
    );
    h.pause();
    h.input.dispatchEvent(new h.win.Event('keyup'));
    assert.equal(h.pauses.length, 2);
    assert.equal(h.sent.length, 2);
    assert.equal(h.sent[1].init.signal?.aborted, false);
  });

  it('opens no list for an answer that came after it moved away', async () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky 2018';
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('input'));
    h.pause();
    h.input.setSelectionRange(7, 7);
    await h.answer(PLACES);
    assert.equal(h.shown(), null);
    assert.equal(h.sent.length, 1);
    assert.equal(h.pauses.length, 1);
  });

  it('opens no list by moving when none is shown', () => {
    const h = harness();
    h.input.focus();
    h.input.value = 'ky';
    h.input.setSelectionRange(2, 2);
    h.input.dispatchEvent(new h.win.Event('keyup'));
    h.input.dispatchEvent(new h.win.Event('click'));
    assert.equal(h.pauses.length, 0);
    assert.equal(h.sent.length, 0);
  });
});

describe('the mouse on a list of suggestions', () => {
  it('writes the row that is clicked, also on a part of it', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    // Not the active row: the clicked one.
    h.key('ArrowDown');
    const field = h.shown()!.children[1].querySelector('.suggestion-field')!;
    h.mouse('click', field);
    assert.equal(h.input.value, 'city=Kyiv ');
    assert.equal(h.input.selectionStart, 10);
    assert.equal(h.doc.activeElement, h.input);
    // A value is a finished term: nothing is asked after it.
    assert.equal(h.shown(), null);
    assert.deepEqual(h.asked(), ['ky']);
    assert.equal(h.pauses.length, 1);
  });

  it('asks at once for the values of a field that is clicked', async () => {
    const h = harness();
    await h.typeFor('co', FIELDS);
    h.mouse('click', h.shown()!.children[0]);
    assert.equal(h.input.value, 'country:');
    assert.deepEqual(h.asked(), ['co', 'country:']);
    assert.equal(h.pauses.length, 1);
  });

  it('keeps the focus in the box when it is pressed on the list', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    assert.equal(h.mouse('mousedown', h.shown()!.children[0]), true);
    assert.equal(h.mouse('mousedown', h.shown()!), true);
    // A press elsewhere in the page is left alone.
    assert.equal(h.mouse('mousedown', h.doc.querySelector('button')!), false);
  });

  it('makes the row under it the active one, without scrolling', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.mouse('mousemove', h.shown()!.children[2]);
    assert.equal(h.active(), 'country=Kyrgyzstan ');
    h.mouse('mousemove', h.shown()!.children[1].firstElementChild!);
    assert.equal(h.active(), 'city=Kyiv ');
    assert.equal(h.doc.querySelectorAll('[aria-selected=true]').length, 1);
    assert.deepEqual(h.scrolled, []);
    // The keys go on from there.
    h.key('ArrowDown');
    assert.equal(h.active(), 'country=Kyrgyzstan ');
  });

  it('does nothing between the rows', async () => {
    const h = harness();
    await h.typeFor('ky', PLACES);
    h.key('ArrowDown');
    h.mouse('mousemove', h.shown()!);
    assert.equal(h.active(), 'city=Kyoto ');
    h.mouse('click', h.shown()!);
    assert.equal(h.input.value, 'ky');
    assert.equal(h.rows().length, 3);
  });
});
