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

// The page's notices: what the server tells the user about the request
// that rendered the page (e.g. filters a quick search skipped), shown as
// transient notifications. The page layout passes them as JSON, in the
// `data-notices` attribute of the toast container, as a list of
// `{"kind": ..., "text": ...}` objects (see Utils.Notices).

// With the extension, as the unit tests run this file directly in Node.
import { TOAST_CONTAINER_ID, type ToastKind, parseToastKind } from './toast.ts';

/** A notice to show. */
export type Notice = { text: string; kind: ToastKind };

/** Shows a notification, see notify.ts. */
export type Notify = (text: string, kind: ToastKind) => void;

/**
 * Parses a notice (e.g. from a server reply): an object with a text and
 * a kind, which defaults to 'info' if missing or unknown.
 *
 * @returns the notice, or null if it isn't one
 */
export function parseNotice(item: unknown): Notice | null {
  if (
    typeof item !== 'object' ||
    item === null ||
    !('text' in item) ||
    typeof item.text !== 'string'
  ) {
    return null;
  }
  const kind = 'kind' in item ? item.kind : undefined;
  return { text: item.text, kind: parseToastKind(kind) };
}

/** Told when some of the page's notices can't be shown. */
export const BROKEN_NOTICES_MESSAGE =
  'A message from the server could not be shown.';

/** The page's notices, and whether some of them were broken. */
export type PageNotices = { notices: Notice[]; broken: boolean };

/**
 * Parses the page's notices from their JSON. Anything that isn't a
 * notice is skipped (and logged, telling that some were broken): a
 * broken notice shouldn't keep the others, or the page's scripts, from
 * working.
 */
export function parseNotices(json: string | null): PageNotices {
  if (json === null || json === '') {
    return { notices: [], broken: false };
  }
  let value: unknown;
  try {
    value = JSON.parse(json);
  } catch (err) {
    console.error('Invalid page notices:', err);
    return { notices: [], broken: true };
  }
  if (!Array.isArray(value)) {
    console.error('Invalid page notices:', value);
    return { notices: [], broken: true };
  }
  const notices: Notice[] = [];
  let broken = false;
  for (const item of value as unknown[]) {
    const notice = parseNotice(item);
    if (notice === null) {
      console.error('Invalid page notice:', item);
      broken = true;
    } else {
      notices.push(notice);
    }
  }
  return { notices, broken };
}

/**
 * Shows the page's notices; if some are broken (a server bug), also
 * tells that a message is missing, the details being in the console.
 *
 * @returns how many notices were shown
 */
export function showPageNotices(
  notify: Notify,
  doc: Pick<Document, 'getElementById'> = document,
): number {
  const container = doc.getElementById(TOAST_CONTAINER_ID);
  const { notices, broken } = parseNotices(
    container?.getAttribute('data-notices') ?? null,
  );
  for (const notice of notices) {
    notify(notice.text, notice.kind);
  }
  if (broken) {
    notify(BROKEN_NOTICES_MESSAGE, 'warning');
  }
  return notices.length;
}
