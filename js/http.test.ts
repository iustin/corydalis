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
import {
  RequestError,
  SESSION_EXPIRED_MESSAGE,
  getJSON,
  getPagePart,
  isSessionExpired,
  requestFailureMessage,
  requestJSON,
} from './http.ts';

const PAGE = 'https://cory.example/folder/a';

type Sent = { url: string; init: RequestInit };

/**
 * A fake fetch, answering every request with the given response (or
 * failing with the given error), and recording the requests in `sent`.
 */
function fakeFetch(answer: () => Response | Error) {
  const sent: Sent[] = [];
  const fetch = (url: string, init?: RequestInit) => {
    sent.push({ url: url, init: init ?? {} });
    const result = answer();
    return result instanceof Error
      ? Promise.reject(result)
      : Promise.resolve(result);
  };
  return { fetch: fetch as typeof globalThis.fetch, sent };
}

const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), {
    status,
    headers: { 'Content-Type': 'application/json' },
  });

/** Sends a request with a fake fetch, returning the request sent. */
async function sentFor(
  method: 'GET' | 'PUT' | 'DELETE',
  url: string,
  token: string | null = 'abc123',
): Promise<Sent> {
  const { fetch, sent } = fakeFetch(() => json({}));
  await requestJSON(method, url, {
    fetch,
    pageUrl: PAGE,
    csrfToken: () => token,
  });
  assert.equal(sent.length, 1);
  return sent[0];
}

const headers = (s: Sent) => s.init.headers as Record<string, string>;

/** Returns the error a request fails with, given the server's answer. */
async function failureFor(answer: () => Response | Error) {
  const { fetch } = fakeFetch(answer);
  try {
    await getJSON('/x', { fetch, pageUrl: PAGE });
  } catch (err) {
    assert.ok(err instanceof RequestError);
    return { status: err.status, kind: err.kind, details: err.message };
  }
  assert.fail('the request did not fail');
}

describe('requestJSON', () => {
  it('returns the parsed reply', async () => {
    const { fetch } = fakeFetch(() => json({ text: 'hi', n: [1, 2] }));
    const reply = await getJSON('/x', { fetch, pageUrl: PAGE });
    assert.deepEqual(reply, { text: 'hi', n: [1, 2] });
  });

  it('sends the method, asks for JSON, and keeps the session', async () => {
    const sent = await sentFor('PUT', '/image/flag/a/b');
    assert.equal(sent.url, '/image/flag/a/b');
    assert.equal(sent.init.method, 'PUT');
    assert.equal(headers(sent).Accept, 'application/json');
    assert.equal(sent.init.credentials, 'same-origin');
  });

  for (const method of ['PUT', 'DELETE'] as const) {
    it(`sends the CSRF token on ${method}`, async () => {
      const sent = await sentFor(method, '/x');
      assert.equal(headers(sent)[CSRF_HEADER], 'abc123');
    });
  }

  it('does not send the CSRF token on GET', async () => {
    const sent = await sentFor('GET', '/x');
    assert.equal(headers(sent)[CSRF_HEADER], undefined);
  });

  it('does not send the CSRF token to other origins', async () => {
    const sent = await sentFor('PUT', 'https://other.example/x');
    assert.equal(headers(sent)[CSRF_HEADER], undefined);
  });

  it('sends no CSRF header if the page has no token', async () => {
    const sent = await sentFor('PUT', '/x', null);
    assert.equal(CSRF_HEADER in headers(sent), false);
  });

  it('fails with the HTTP status on an error reply', async () => {
    assert.deepEqual(
      await failureFor(
        () => new Response('no', { status: 403, statusText: 'Forbidden' }),
      ),
      { status: 403, kind: 'error', details: 'Forbidden' },
    );
  });

  it('fails with status 0 on a network error', async () => {
    assert.deepEqual(await failureFor(() => new TypeError('Failed to fetch')), {
      status: 0,
      kind: 'error',
      details: 'Failed to fetch',
    });
  });

  it('fails with status 0 if fetch fails with a non-error', async () => {
    const fetch = (() =>
      Promise.reject('offline')) as unknown as typeof globalThis.fetch;
    await assert.rejects(
      getJSON('/x', { fetch, pageUrl: PAGE }),
      (err) =>
        err instanceof RequestError &&
        err.status === 0 &&
        err.message.includes('offline'),
    );
  });

  it('can be stopped', async () => {
    const stop = new AbortController();
    // Fails when the signal is aborted, as the browser's fetch does.
    const fetch = ((_url: string, init?: RequestInit) =>
      new Promise((_resolve, reject) => {
        init?.signal?.addEventListener('abort', () =>
          reject(new DOMException('stopped', 'AbortError')),
        );
      })) as typeof globalThis.fetch;
    const reply = getJSON('/x', { fetch, pageUrl: PAGE, signal: stop.signal });
    stop.abort();
    await assert.rejects(
      reply,
      (err) => err instanceof RequestError && err.status === 0,
    );
  });

  it("defaults to the page's token and the browser's fetch", async (t) => {
    const doc = new JSDOM('<meta name="csrf-token" content="t1">', {
      url: PAGE,
    }).window.document;
    const { fetch, sent } = fakeFetch(() => json({}));
    t.mock.method(globalThis, 'fetch', fetch);
    const global = globalThis as { document?: Document };
    global.document = doc;
    try {
      await requestJSON('PUT', '/x');
    } finally {
      delete global.document;
    }
    assert.equal(sent.length, 1);
    assert.equal(headers(sent[0])[CSRF_HEADER], 't1');
  });

  it('fails with a parser error if the reply is not JSON', async () => {
    const failure = await failureFor(
      () => new Response('<html>', { status: 200 }),
    );
    assert.equal(failure.status, 200);
    assert.equal(failure.kind, 'parsererror');
  });
});

describe('getPagePart', () => {
  const html = (body: string) =>
    new Response(body, { headers: { 'Content-Type': 'text/html' } });

  it('returns the reply as text', async () => {
    const { fetch } = fakeFetch(() => html('<ul><li>a</li></ul>'));
    const part = await getPagePart('/part', { fetch, pageUrl: PAGE });
    assert.equal(part, '<ul><li>a</li></ul>');
  });

  it('asks for HTML with the session, and refuses a redirect', async () => {
    const { fetch, sent } = fakeFetch(() => html(''));
    await getPagePart('/part?q=a', { fetch, pageUrl: PAGE });
    assert.equal(sent.length, 1);
    assert.equal(sent[0].url, '/part?q=a');
    assert.equal(sent[0].init.method, 'GET');
    assert.equal(headers(sent[0]).Accept, 'text/html');
    assert.equal(sent[0].init.credentials, 'same-origin');
    assert.equal(sent[0].init.redirect, 'error');
  });

  it('passes the signal to the request', async () => {
    const { fetch, sent } = fakeFetch(() => html(''));
    const { signal } = new AbortController();
    await getPagePart('/part', { fetch, pageUrl: PAGE, signal });
    assert.equal(sent[0].init.signal, signal);
  });

  it('fails with the HTTP status on an error reply', async () => {
    const { fetch } = fakeFetch(
      () => new Response('no', { status: 404, statusText: 'Not Found' }),
    );
    await assert.rejects(
      getPagePart('/part', { fetch, pageUrl: PAGE }),
      new RequestError(404, 'error', 'Not Found'),
    );
  });

  it('fails with status 0 when the request fails', async () => {
    // As a refused redirect does.
    const { fetch } = fakeFetch(() => new TypeError('Failed to fetch'));
    await assert.rejects(
      getPagePart('/part', { fetch, pageUrl: PAGE }),
      new RequestError(0, 'error', 'Failed to fetch'),
    );
  });

  it('fails with status 0 when the reply breaks off', async () => {
    const broken = html('');
    broken.text = () => Promise.reject(new TypeError('terminated'));
    const { fetch } = fakeFetch(() => broken);
    await assert.rejects(
      getPagePart('/part', { fetch, pageUrl: PAGE }),
      new RequestError(0, 'error', 'terminated'),
    );
  });

  it('fails with the error of the signal when it was stopped', async () => {
    const stop = new AbortController();
    // The fake fails when the signal is aborted, as the browser's fetch
    // does, but with another error. So the test shows that getPagePart
    // fails with the reason of the signal, and not with fetch's error.
    const fetch = ((_url: string, init?: RequestInit) =>
      new Promise((_resolve, reject) => {
        init?.signal?.addEventListener('abort', () =>
          reject(new TypeError('some other error')),
        );
      })) as typeof globalThis.fetch;
    const part = getPagePart('/part', {
      fetch,
      pageUrl: PAGE,
      signal: stop.signal,
    });
    stop.abort();
    await assert.rejects(
      part,
      (err) => err === stop.signal.reason && !(err instanceof RequestError),
    );
  });

  it("fails with the signal's error when the reply is stopped", async () => {
    const stop = new AbortController();
    const reply = html('');
    reply.text = () => {
      stop.abort();
      return Promise.reject(new TypeError('terminated'));
    };
    const { fetch } = fakeFetch(() => reply);
    await assert.rejects(
      getPagePart('/part', { fetch, pageUrl: PAGE, signal: stop.signal }),
      (err) => err === stop.signal.reason,
    );
  });
});

describe('isSessionExpired', () => {
  it('recognises the rejection of a request without a valid session', () => {
    assert.equal(isSessionExpired(401), true);
  });
  for (const status of [0, 200, 403, 404, 500]) {
    it(`does not treat ${status} as an expired session`, () => {
      assert.equal(isSessionExpired(status), false);
    });
  }
});

describe('requestFailureMessage', () => {
  const what = 'get the image information';

  it('asks to log in again when the session expired', () => {
    const err = new RequestError(401, 'error', 'Unauthorized');
    assert.equal(requestFailureMessage(what, err), SESSION_EXPIRED_MESSAGE);
  });
  it('gives the HTTP status of other failed requests', () => {
    const err = new RequestError(404, 'error', 'Not Found');
    assert.equal(
      requestFailureMessage(what, err),
      'Could not get the image information: 404 Not Found',
    );
  });
  it('copes with an empty status text', () => {
    const err = new RequestError(500, 'error', '');
    assert.equal(
      requestFailureMessage(what, err),
      'Could not get the image information: 500',
    );
  });
  it('gives the reason when the server was not reached', () => {
    const err = new RequestError(0, 'error', 'Failed to fetch');
    assert.equal(
      requestFailureMessage(what, err),
      'Could not get the image information: Failed to fetch',
    );
  });
  it('reports other errors too', () => {
    assert.equal(
      requestFailureMessage(what, new TypeError('bad URL')),
      'Could not get the image information: TypeError: bad URL',
    );
  });
});
