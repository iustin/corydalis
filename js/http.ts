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

// Requests to the server, for JSON or for a part of a page. All requests
// from the frontend go through here (the linter forbids using fetch
// directly elsewhere), so that state-changing ones always carry the CSRF
// token, see csrf.ts.

// With the extension, as the unit tests run this file directly in Node.
import { CSRF_HEADER, csrfTokenFromPage, needsCsrfToken } from './csrf.ts';

/** The HTTP methods the frontend uses. */
export type Method = 'GET' | 'POST' | 'PUT' | 'DELETE';

/**
 * A failed request.
 *
 * - `status` is the HTTP status, or 0 if there was no response (a
 *   network error, a refused redirect); `getPagePart` also gives 0
 *   for a reply that broke off;
 * - `kind` is `error` for a failed request (a network error, or an HTTP
 *   status other than 2xx), or `parsererror` if the reply wasn't JSON;
 * - the message holds the details: the HTTP status text, or the error.
 */
export class RequestError extends Error {
  readonly status: number;
  readonly kind: 'error' | 'parsererror';

  constructor(status: number, kind: 'error' | 'parsererror', details: string) {
    super(details);
    this.name = 'RequestError';
    this.status = status;
    this.kind = kind;
  }
}

/**
 * Dependencies of a request (`requestJSON`, `getPagePart`), replaceable
 * in the tests.
 */
export type RequestEnv = {
  /** The fetch implementation; defaults to the browser's. */
  fetch?: typeof fetch;
  /** The URL of the page; defaults to the document's base URL. */
  pageUrl?: string;
  /** Returns the CSRF token; defaults to the one in the page. */
  csrfToken?: () => string | null;
  /**
   * Stops the request when aborted. The request then fails as any other
   * does: the signal tells that it was stopped on purpose.
   */
  signal?: AbortSignal;
};

function errorText(err: unknown): string {
  return err instanceof Error ? err.message : String(err);
}

/**
 * Sends a request and returns its response, which is a successful one
 * (2xx). `accept` is the kind of reply to ask for. `init` has further
 * options of the request, such as `redirect` or `signal`; its `method`,
 * `headers` and `credentials` are not used.
 *
 * State-changing requests to the page's origin carry the CSRF token.
 *
 * @throws RequestError if the request fails
 */
async function send(
  method: Method,
  url: string,
  accept: string,
  env: RequestEnv,
  init: RequestInit = {},
): Promise<Response> {
  const headers: Record<string, string> = { Accept: accept };
  if (needsCsrfToken(method, url, env.pageUrl ?? document.baseURI)) {
    const token = (env.csrfToken ?? csrfTokenFromPage)();
    if (token !== null) {
      headers[CSRF_HEADER] = token;
    }
  }
  const doFetch = env.fetch ?? fetch;
  let response: Response;
  try {
    response = await doFetch(url, {
      ...init,
      method,
      headers,
      credentials: 'same-origin',
    });
  } catch (err) {
    throw new RequestError(0, 'error', errorText(err));
  }
  if (!response.ok) {
    throw new RequestError(response.status, 'error', response.statusText);
  }
  return response;
}

/**
 * Sends a request expecting a JSON reply, and returns the parsed reply.
 *
 * The request asks for JSON (via the Accept header), so that the server
 * replies with JSON rather than HTML, also for errors such as a missing
 * session (401).
 *
 * @throws RequestError if the request fails, or the reply isn't JSON
 */
export async function requestJSON<T>(
  method: Method,
  url: string,
  env: RequestEnv = {},
): Promise<T> {
  const response = await send(method, url, 'application/json', env, {
    signal: env.signal,
  });
  try {
    return (await response.json()) as T;
  } catch (err) {
    throw new RequestError(response.status, 'parsererror', errorText(err));
  }
}

/** Gets a JSON document, see requestJSON. */
export function getJSON<T>(url: string, env: RequestEnv = {}): Promise<T> {
  return requestJSON<T>('GET', url, env);
}

/**
 * Gets a part of a page: HTML that a script puts into the page it runs
 * in, returned as text.
 *
 * A redirect counts as a failed request, with status 0. `fetch` would
 * follow it and return the page that it leads to, and that page is
 * not the part that was asked for. (The server answers a request for
 * a part with 401 when a login is needed, see `isPagePart` in
 * `src/Foundation.hs`, so this is a second guard.)
 *
 * @throws RequestError if the request fails; if it was stopped by
 *   `env.signal`, the error of the signal instead (an `AbortError`,
 *   unless the signal was aborted with another reason)
 */
export async function getPagePart(
  url: string,
  env: RequestEnv = {},
): Promise<string> {
  const { signal } = env;
  try {
    const response = await send('GET', url, 'text/html', env, {
      redirect: 'error',
      signal,
    });
    return await response.text();
  } catch (err) {
    if (signal?.aborted) {
      throw signal.reason;
    }
    if (err instanceof RequestError) {
      throw err;
    }
    // The reply ended before all of it arrived.
    throw new RequestError(0, 'error', errorText(err));
  }
}

/**
 * Whether a failed request was rejected for lack of a valid session:
 * the user logged out, or the session expired. The server replies with
 * 401 to a request for JSON or for a part of a page in that case,
 * instead of redirecting to the login page as it does for pages.
 */
export function isSessionExpired(status: number): boolean {
  return status === 401;
}

/** The message for a request rejected by isSessionExpired. */
export const SESSION_EXPIRED_MESSAGE =
  'Your session has expired: reload the page to log in again.';

/**
 * Returns the message to show the user for a failed request, given what
 * the request was for (e.g. "get a random image").
 */
export function requestFailureMessage(what: string, err: unknown): string {
  if (!(err instanceof RequestError)) {
    return `Could not ${what}: ${String(err)}`;
  }
  if (isSessionExpired(err.status)) {
    return SESSION_EXPIRED_MESSAGE;
  }
  // Without a status, the request didn't reach the server (or got no
  // answer), and the message says why.
  const reason =
    err.status === 0 ? err.message : `${err.status} ${err.message}`.trim();
  return `Could not ${what}: ${reason}`;
}
