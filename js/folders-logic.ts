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

// Filtering the folders of the folders list by name and by kind: the
// part without the page (see folders.ts).

/**
 * The form in which names and filters are compared: without the case
 * and the accents of the letters.
 */
export function normalise(text: string): string {
  return text.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase();
}

/** What to show of the folders: all of them if nothing is set. */
export interface FolderFilter {
  /** The words (normalised) that a name must all contain. */
  readonly words: readonly string[];
  /** The kinds to show (as the folders carry them); empty for any. */
  readonly kinds: ReadonlySet<string>;
}

/** The words of a filter as typed by the user. */
export function filterWords(text: string): string[] {
  return normalise(text)
    .split(/\s+/)
    .filter((word) => word !== '');
}

/** Whether anything is set in the filter, so that it can leave folders out. */
export function isFiltering(filter: FolderFilter): boolean {
  return filter.words.length > 0 || filter.kinds.size > 0;
}

/** Whether a folder, of the given (normalised) name and kind, is shown. */
export function matchesFolder(
  filter: FolderFilter,
  name: string,
  kind: string,
): boolean {
  return (
    (filter.kinds.size === 0 || filter.kinds.has(kind)) &&
    filter.words.every((word) => name.includes(word))
  );
}

const count = (n: number) => n.toLocaleString('en-US');

/** A noun, for one thing and for several. */
export type Noun = readonly [one: string, many: string];

export const FOLDERS: Noun = ['folder', 'folders'];
export const EVENTS: Noun = ['event', 'events'];
const PICTURES: Noun = ['picture', 'pictures'];

/** A number of things with their noun: "1 folder", "1,403 folders". */
export const counted = (n: number, [one, many]: Noun) =>
  `${count(n)} ${n === 1 ? one : many}`;

/**
 * What a filter found, in words: the folders shown, of how many, with
 * the number of their pictures. The noun says what the page calls the
 * folders it filters.
 */
export function describeMatches(
  shown: number,
  total: number,
  pictures: number,
  noun: Noun = FOLDERS,
): string {
  if (shown === 0) {
    return `No match among ${counted(total, noun)}`;
  }
  return (
    `${count(shown)} of ${counted(total, noun)}` +
    ` · ${counted(pictures, PICTURES)}`
  );
}

/**
 * The kind of the folders that are not events, as the pages give it in
 * `data-kind` (`folderKindData` in `src/Handler/FolderGroups.hs`). The
 * kinds of events are named there by their keyword, as searches and a
 * folder's `corydalis.yaml` name them.
 */
export const DAY_TO_DAY = 'day-to-day';

/**
 * The group of folders that an address's fragment names, as the pages
 * of the folders name them (`groupId` in `src/Handler/List.hs`): a
 * month ("#m2024-03"), a year ("#y2024") or the folders without a
 * date ("#undated"). Gives the test telling
 * whether a folder's month ("2024-03", or empty without a date) is of
 * the group, or null for any other fragment.
 */
export function groupOfFragment(
  fragment: string,
): ((month: string) => boolean) | null {
  if (fragment === '#undated') return (month) => month === '';
  const m = /^#m(\d+-\d{2})$/.exec(fragment);
  if (m) return (month) => month === m[1];
  const y = /^#y(\d+)$/.exec(fragment);
  if (y) return (month) => month.startsWith(`${y[1]}-`);
  return null;
}
