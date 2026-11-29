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

/** Whether the filter leaves any folder out. */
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

const counted = (n: number, one: string, many: string) =>
  `${count(n)} ${n === 1 ? one : many}`;

/** What a filter found, in words: the folders shown, of how many. */
export function describeMatches(
  shown: number,
  total: number,
  pictures: number,
): string {
  if (shown === 0) {
    return `No match among ${counted(total, 'folder', 'folders')}`;
  }
  return (
    `${count(shown)} of ${counted(total, 'folder', 'folders')}` +
    ` · ${counted(pictures, 'picture', 'pictures')}`
  );
}
