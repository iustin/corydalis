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

// The logic of the search boxes' suggestions that needs no page: plain
// functions on texts and numbers, tested without a browser.
// `suggest.ts` uses them on the page.

/**
 * The text to ask suggestions for: the text of the box up to the caret,
 * which the server completes (see `getSearchCompleteR`). Null when
 * nothing is to be asked:
 *
 * - fewer than two characters are typed before the caret, not
 *   counting spaces around them. The server suggests nothing for one
 *   character: a plain word gets suggestions from two characters on,
 *   and the shortest field with its sign has two (`f:`);
 * - a part of the text is selected;
 * - the caret is directly before a character other than a space or a
 *   closing parenthesis: inside a word, or right before one. A picked
 *   suggestion replaces only the text up to the caret, so the rest of
 *   the word would be left after the written term.
 *
 * @param value the text of the box
 * @param start where the selection starts (the caret, when nothing is
 *   selected)
 * @param end where the selection ends
 */
export function textToComplete(
  value: string,
  start: number,
  end: number,
): string | null {
  if (start !== end) {
    return null;
  }
  const typed = value.slice(0, start);
  const behind = value.slice(start);
  if (typed.trim().length < 2 || !/^(\s|\)|$)/u.test(behind)) {
    return null;
  }
  return typed;
}

/** The text of a box and the place of its caret. */
export type BoxText = {
  readonly value: string;
  readonly caret: number;
};

/**
 * The text of a box once a suggestion is picked. The suggestion says
 * what the text up to the caret becomes (`writes`); what was behind the
 * caret stays, and the caret is put after the written text.
 *
 * A suggestion that ends a term ends with a space: a space behind the
 * caret is then not kept, so that the terms stay one space apart.
 */
export function textAfterPick(
  writes: string,
  value: string,
  caret: number,
): BoxText {
  const behind = value.slice(caret);
  const kept =
    writes.endsWith(' ') && behind.startsWith(' ') ? behind.slice(1) : behind;
  return { value: writes + kept, caret: writes.length };
}

/**
 * The row that an arrow key makes the active one, in a list of `rows`
 * rows: the next one (`step` 1) or the one before (`step` -1), going
 * round at the ends. With no active row (null), ArrowDown (`step` 1)
 * leads to the first row and ArrowUp to the last. Null for a list
 * without rows.
 */
export function steppedRow(
  active: number | null,
  rows: number,
  step: 1 | -1,
): number | null {
  if (rows <= 0) {
    return null;
  }
  if (active === null) {
    return step === 1 ? 0 : rows - 1;
  }
  return (active + step + rows) % rows;
}

/** What the script measures to place a list, in px of the window. */
export type Measured = {
  /** The top edge of the box. */
  readonly boxTop: number;
  /** The bottom edge of the box, where the list hangs from. */
  readonly boxBottom: number;
  /** The left edge of the box. The list starts at the same edge. */
  readonly boxLeft: number;
  /**
   * The height of the list before its room is known: its rows, up to
   * the style sheet's own limit.
   */
  readonly listHeight: number;
  readonly windowWidth: number;
  readonly windowHeight: number;
};

/** Where a list goes, and how much room it has there (in px). */
export type ListPlace = {
  /** Whether the list opens over the box, and not under it. */
  readonly opensUp: boolean;
  /**
   * The room from the left edge of the list to the right edge of the
   * window, less the margin.
   */
  readonly width: number;
  /**
   * The room from the box to the bottom edge of the window, or to the
   * top edge when the list opens over the box, less the margin.
   */
  readonly height: number;
};

/**
 * Where the list of a box goes. It goes under the box. When it does
 * not fit there and there is more room over the box, it goes over the
 * box. `margin` is how far (in px) the list stays from the edges of
 * the window.
 */
export function listPlace(measured: Measured, margin: number): ListPlace {
  const below = measured.windowHeight - measured.boxBottom;
  const above = measured.boxTop;
  const opensUp = measured.listHeight + margin > below && above > below;
  const room = (px: number) => Math.max(px - margin, 0);
  return {
    opensUp,
    width: room(measured.windowWidth - measured.boxLeft),
    height: room(opensUp ? above : below),
  };
}

/**
 * The server's answers to the last texts asked, so that a text that
 * comes again (a letter typed and deleted) is answered at once. It
 * holds at most `most` answers: one more replaces the one that has been
 * there for the longest.
 *
 * An answer is kept until the page is left. If the library is scanned
 * again in that time, a remembered answer can be out of date; the next
 * page asks anew.
 */
export class RememberedAnswers {
  private readonly answers = new Map<string, string>();
  private readonly most: number;

  constructor(most: number) {
    this.most = most;
  }

  /** The answer to a text, if it is remembered. */
  get(text: string): string | undefined {
    return this.answers.get(text);
  }

  /** Remembers the answer to a text. */
  set(text: string, answer: string): void {
    // Deleted first, so that it counts as the newest.
    this.answers.delete(text);
    this.answers.set(text, answer);
    for (const oldest of this.answers.keys()) {
      if (this.answers.size <= this.most) {
        break;
      }
      this.answers.delete(oldest);
    }
  }
}
