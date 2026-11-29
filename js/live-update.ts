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
// intervals that follow the server's latency, for as long as it
// changes: no formatting is duplicated here.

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

/**
 * How long to wait before the first update, in milliseconds; the later
 * ones follow how fast the server answers, see updateInterval.
 */
export const UPDATE_INTERVAL = 1000;

/** The shortest wait between updates, in milliseconds. */
export const MIN_UPDATE_INTERVAL = 500;

/** The longest wait between updates, in milliseconds. */
export const MAX_UPDATE_INTERVAL = 10000;

/** How many times the server's latency to wait between updates. */
export const LATENCY_FACTOR = 10;

/** The longest wait after failed updates, in milliseconds. */
export const MAX_RETRY_INTERVAL = 60000;

/** Dependencies of the updates, replaceable in the tests. */
export type LiveUpdatesEnv = {
  /** For the requests to the server. */
  request?: RequestEnv;
  /** Runs a function after a delay; defaults to setTimeout. */
  schedule?: (fn: () => void, ms: number) => void;
  /** The current time, in milliseconds; defaults to performance.now. */
  now?: () => number;
  /**
   * Shows a notification, see notify.ts; without it (e.g. in the
   * tests), notifications go to the console.
   */
  notify?: (text: string, kind: ToastKind) => void;
};

/** The parts being updated, so that each is updated only once. */
const updating = new WeakSet<Element>();

/** The pages already told that their session has expired. */
const toldExpired = new WeakSet<Document>();

/**
 * How many times each part's updates under way were overtaken (see
 * dropUpdatesUnderWay): a reply to an update asked for before then is
 * out of date, and dropped.
 */
const overtaken = new WeakMap<Element, number>();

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
 * The wait before the next update, given the server's (smoothed)
 * latency: a fixed multiple of it, within bounds. A server that answers
 * fast is asked more often, and a slow or busy one (e.g. by the rescan
 * itself) less often, rather than at a fixed rate that is too slow for
 * the first and too fast for the second.
 */
export function updateInterval(latency: number): number {
  return Math.min(
    Math.max(latency * LATENCY_FACTOR, MIN_UPDATE_INTERVAL),
    MAX_UPDATE_INTERVAL,
  );
}

/**
 * The server's latency to go by, given the previous one (if any) and the
 * last measured one: their average, so that a single slow (or fast)
 * reply doesn't swing the wait between updates. The measured one is
 * first bounded by the latency giving the longest wait: one far longer
 * (e.g. a request that was under way while the device slept) would
 * otherwise keep the wait at its longest for many updates after the
 * server is fast again.
 */
export function smoothLatency(
  previous: number | undefined,
  latency: number,
): number {
  const bounded = Math.min(
    Math.max(latency, 0),
    MAX_UPDATE_INTERVAL / LATENCY_FACTOR,
  );
  return previous === undefined ? bounded : (previous + bounded) / 2;
}

/**
 * Shows a new rendering of a part.
 *
 * @throws TypeError if the update isn't a part of a page
 */
function showUpdate(part: Element, update: LiveUpdate): void {
  if (typeof update.html !== 'string' || typeof update.active !== 'boolean') {
    throw new TypeError('Not a part of a page');
  }
  if (shownHtml.get(part) !== update.html) {
    part.innerHTML = update.html;
    shownHtml.set(part, update.html);
  }
  part.setAttribute('data-active', String(update.active));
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
  showUpdate(part, update);
  startLiveUpdates(part, env);
}

/**
 * Drops the reply to the part's update under way, if any, as out of
 * date: for when the part's state is known to have changed since it was
 * asked for (e.g. a rescan was just started). Its updates then go on if
 * the part (by then) still changes, and stop otherwise.
 *
 * Not for an update merely got otherwise (e.g. with the viewer's image
 * information), which may be older than the one under way.
 */
export function dropUpdatesUnderWay(part: Element): void {
  overtaken.set(part, (overtaken.get(part) ?? 0) + 1);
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
  const now = env.now ?? (() => performance.now());
  let failures = 0;
  let latency: number | undefined;
  const active = () => part.getAttribute('data-active') === 'true';
  const update = (): void => {
    // Shown as no longer changing meanwhile (e.g. by applyLiveUpdate).
    if (!active()) {
      updating.delete(part);
      return;
    }
    // Hidden pages wait to be shown again, rather than asking for an
    // update no one sees.
    if (doc.hidden) {
      doc.addEventListener('visibilitychange', update, { once: true });
      return;
    }
    const sentAt = now();
    const asked = overtaken.get(part);
    getJSON<LiveUpdate>(url, env.request)
      .then(
        (reply) => {
          failures = 0;
          latency = smoothLatency(latency, now() - sentAt);
          // Logged in again: should the session expire once more, say so.
          toldExpired.delete(doc);
          // Unless this was overtaken while under way (see
          // dropUpdatesUnderWay).
          if (overtaken.get(part) === asked) {
            showUpdate(part, reply);
          }
          if (active()) {
            schedule(update, updateInterval(latency));
          } else {
            updating.delete(part);
          }
        },
        (err: unknown) => {
          // Overtaken while under way, as for a reply: the failure (e.g.
          // a session that expired before logging in again) may be out
          // of date too, so it's neither told nor retried later.
          if (overtaken.get(part) !== asked) {
            if (active()) {
              schedule(update, UPDATE_INTERVAL);
            } else {
              updating.delete(part);
            }
            return;
          }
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
