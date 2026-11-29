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

// The rescan forms: the navigation bar's (submitted by its rescan
// button), and the curate page's. With scripts, submitting one starts
// the rescan with a JSON request instead of loading a new page: the
// reply's notice is shown as a notification, and the rescan button and
// status link are updated in place right away, then followed while the
// rescan runs (see live-update.ts), as are the page's other live parts
// (the status page's). The forms are marked by a
// `data-rescan` attribute; without scripts, they post as usual.

// With the extension, as the unit tests run this file directly in Node.
import { type RequestEnv, requestFailureMessage, requestJSON } from './http.ts';
import {
  type LiveUpdate,
  type LiveUpdatesEnv,
  applyLiveUpdate,
  dropUpdatesUnderWay,
  startLiveUpdates,
} from './live-update.ts';
import { type Notify, parseNotice } from './notices.ts';

/** The id of the navigation bar's rescan button and status link. */
export const RESCAN_STATUS_ID = 'rescan-status';

/**
 * The notice shown for a started rescan whose reply has none (which the
 * server always sends).
 */
export const RESCAN_STARTED = 'Rescan started';

/** The server's reply to a rescan request. */
export type RescanReply = {
  /** The notice to show. */
  notice?: unknown;
  /** The new rescan button and status link. */
  'rescan-status'?: LiveUpdate;
};

/** Dependencies of the rescan requests, replaceable in the tests. */
export type RescanEnv = {
  /** Shows a notification. */
  notify: Notify;
  /** For the requests to the server. */
  request?: RequestEnv;
  /** For following the rescan, see live-update.ts. */
  liveUpdates?: LiveUpdatesEnv;
};

/**
 * Starts a rescan by posting to the given URL, then shows the reply's
 * notice and the new rescan status, and follows the rescan in the
 * page's other live parts; or tells why it failed.
 */
export async function startRescan(
  url: string,
  doc: Pick<Document, 'getElementById' | 'querySelectorAll'>,
  env: RescanEnv,
): Promise<void> {
  let reply: RescanReply | null;
  try {
    reply = await requestJSON<RescanReply | null>('POST', url, env.request);
  } catch (err) {
    env.notify(requestFailureMessage('start a rescan', err), 'danger');
    return;
  }
  if (typeof reply !== 'object' || reply === null) {
    console.error('Invalid rescan reply:', reply);
    reply = {};
  }
  const notice = parseNotice(reply.notice);
  if (notice !== null) {
    env.notify(notice.text, notice.kind);
  } else {
    // The rescan started all the same.
    console.error('Invalid rescan notice:', reply.notice);
    env.notify(RESCAN_STARTED, 'success');
  }
  const liveEnv = { notify: env.notify, ...env.liveUpdates };
  const part = doc.getElementById(RESCAN_STATUS_ID);
  const status = reply['rescan-status'];
  if (part !== null && status !== undefined) {
    try {
      applyLiveUpdate(part, status, liveEnv);
      // A reply to an update under way may be from before the rescan.
      dropUpdatesUnderWay(part);
    } catch (err) {
      // The rescan started anyway; the button shows it at the next page.
      console.error('Invalid rescan status:', err);
    }
  }
  // The page's other live parts (e.g. the status page's progress) were
  // rendered before the rescan, which they now follow too, until their
  // server says the rescan has ended (possibly at the first update).
  // Those already being updated go on, without the reply to an update
  // under way, which may be from before the rescan.
  for (const other of doc.querySelectorAll('[data-live-url]')) {
    if (other.id !== RESCAN_STATUS_ID) {
      dropUpdatesUnderWay(other);
      other.setAttribute('data-active', 'true');
      startLiveUpdates(other, liveEnv);
    }
  }
}

/**
 * Makes the page's rescan forms start the rescan with a JSON request.
 *
 * @returns how many forms were set up
 */
export function setupRescanForms(
  env: RescanEnv,
  doc: Document = document,
): number {
  const forms = doc.querySelectorAll<HTMLFormElement>('form[data-rescan]');
  for (const form of forms) {
    form.addEventListener('submit', (event) => {
      event.preventDefault();
      startRescan(form.action, doc, env).catch((err: unknown) => {
        // startRescan tells the user about its failures itself, so
        // this only gets those of telling (env.notify throwing): another
        // notification would most likely fail too, so this logs.
        console.error('Starting a rescan failed:', err);
      });
    });
  }
  return forms.length;
}
