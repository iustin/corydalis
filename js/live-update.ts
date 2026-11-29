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

// Updates parts of pages in place for as long as they change, e.g. the
// status page's progress bars and cards while the repository is being
// scanned. The server renders such a part as usual, marking it with a
// `data-live-url` attribute, where it also serves the part on its own,
// and with a `data-active` attribute, telling whether the part still
// changes. The part is then replaced by the server's new rendering at
// regular intervals, for as long as it changes: no formatting is
// duplicated here.

// With the extension, as the unit tests run this file directly in Node.
import {
  type RequestEnv,
  RequestError,
  SESSION_EXPIRED_MESSAGE,
  getJSON,
  isSessionExpired,
} from './http.ts';
import type { ToastKind } from './toast.ts';

/** A part of a page, as served at its `data-live-url`. */
export type LiveUpdate = {
  /** The part's HTML. */
  html: string;
  /** Whether it still changes, i.e. whether to ask again. */
  active: boolean;
};

/** How long to wait between updates, in milliseconds. */
export const UPDATE_INTERVAL = 2000;

/** The longest wait after failed updates, in milliseconds. */
export const MAX_RETRY_INTERVAL = 60000;

/** Dependencies of the updates, replaceable in the tests. */
export type LiveUpdatesEnv = {
  /** For the requests to the server. */
  request?: RequestEnv;
  /** Runs a function after a delay; defaults to setTimeout. */
  schedule?: (fn: () => void, ms: number) => void;
  /**
   * Shows a notification, see notify.ts; without it (on pages without
   * Bootstrap), notifications go to the console.
   */
  notify?: (text: string, kind: ToastKind) => void;
};

/** The parts being updated, so that each is updated only once. */
const updating = new WeakSet<Element>();

/** The pages already told that their session has expired. */
const toldExpired = new WeakSet<Document>();

/**
 * The HTML last shown in each part, so that an unchanged rendering
 * isn't shown again: replacing a part's contents restarts its
 * animations (e.g. a spinning icon) and loses its focus and tooltip.
 */
const shownHtml = new WeakMap<Element, string>();

/**
 * The wait before the next update after the given number of failed
 * updates in a row: it doubles with each one, up to MAX_RETRY_INTERVAL,
 * so that a server that is down (e.g. restarting) is not asked too
 * often.
 */
export function retryInterval(failures: number): number {
  return Math.min(UPDATE_INTERVAL * 2 ** failures, MAX_RETRY_INTERVAL);
}

/**
 * Shows a new rendering of a part, and starts updating it if it still
 * changes (see startLiveUpdates).
 *
 * @throws TypeError if the update isn't a part of a page
 */
export function applyLiveUpdate(
  part: Element,
  update: LiveUpdate,
  env: LiveUpdatesEnv = {},
): void {
  if (typeof update.html !== 'string' || typeof update.active !== 'boolean') {
    throw new TypeError('Not a part of a page');
  }
  if (shownHtml.get(part) !== update.html) {
    part.innerHTML = update.html;
    shownHtml.set(part, update.html);
  }
  part.setAttribute('data-active', String(update.active));
  startLiveUpdates(part, env);
}

/**
 * Starts updating a part, if it has a URL, still changes and isn't
 * already being updated. Updates stop once the part no longer changes, or the session
 * has expired; they pause while the page is hidden, and wait longer
 * after failures.
 *
 * @returns whether updates started
 */
export function startLiveUpdates(
  part: Element,
  env: LiveUpdatesEnv = {},
): boolean {
  const url = part.getAttribute('data-live-url');
  if (
    !url ||
    part.getAttribute('data-active') !== 'true' ||
    updating.has(part)
  ) {
    return false;
  }
  updating.add(part);
  const doc = part.ownerDocument;
  const schedule =
    env.schedule ??
    ((fn: () => void, ms: number) => {
      setTimeout(fn, ms);
    });
  const notify =
    env.notify ??
    ((text: string) => {
      console.warn(text);
    });
  let failures = 0;
  const update = (): void => {
    // Hidden pages wait to be shown again, rather than asking for an
    // update no one sees.
    if (doc.hidden) {
      doc.addEventListener('visibilitychange', update, { once: true });
      return;
    }
    getJSON<LiveUpdate>(url, env.request)
      .then(
        (reply) => {
          failures = 0;
          // Logged in again: should the session expire once more, say so.
          toldExpired.delete(doc);
          applyLiveUpdate(part, reply, env);
          if (reply.active) {
            schedule(update, UPDATE_INTERVAL);
          } else {
            updating.delete(part);
          }
        },
        (err: unknown) => {
          if (err instanceof RequestError && isSessionExpired(err.status)) {
            // Asking again won't help: the part stays as it was.
            updating.delete(part);
            if (!toldExpired.has(doc)) {
              toldExpired.add(doc);
              notify(SESSION_EXPIRED_MESSAGE, 'warning');
            }
            return;
          }
          // E.g. the server is restarting: the part stays as it was
          // until it answers again.
          console.error('Live update from', url, 'failed:', err);
          failures += 1;
          schedule(update, retryInterval(failures));
        },
      )
      .catch((err: unknown) => {
        // A broken reply (e.g. not a part): asking again won't help.
        console.error('Live update from', url, 'failed:', err);
        updating.delete(part);
      });
  };
  schedule(update, UPDATE_INTERVAL);
  return true;
}

/**
 * Starts updating the page's parts that still change.
 *
 * @returns how many parts are being updated
 */
export function setupLiveUpdates(
  doc: Document = document,
  env: LiveUpdatesEnv = {},
): number {
  let started = 0;
  for (const part of doc.querySelectorAll('[data-live-url]')) {
    if (startLiveUpdates(part, env)) {
      started += 1;
    }
  }
  return started;
}
