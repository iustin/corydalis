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

import {
  type Measured,
  RememberedAnswers,
  listPlace,
  steppedRow,
  textAfterPick,
  textToComplete,
} from './suggest-logic.ts';

describe('textToComplete', () => {
  it('is the whole text with the caret at its end', () => {
    assert.equal(textToComplete('year:2018 cou', 13, 13), 'year:2018 cou');
  });

  it('keeps the spaces of the text, which end a term', () => {
    assert.equal(textToComplete(' kyo ', 5, 5), ' kyo ');
  });

  it('is the text up to the caret, before a space', () => {
    assert.equal(textToComplete('cou year:2018', 3, 3), 'cou');
  });

  it('is the text up to the caret, before a closing parenthesis', () => {
    assert.equal(textToComplete('(kyo) 2018', 4, 4), '(kyo');
  });

  it('is nothing with the caret inside a word, or right before one', () => {
    assert.equal(textToComplete('country', 3, 3), null);
    assert.equal(textToComplete('city="new yo"', 12, 12), null);
    assert.equal(textToComplete('(kyo(', 4, 4), null);
  });

  it('is nothing when nothing is typed before the caret', () => {
    assert.equal(textToComplete('', 0, 0), null);
    assert.equal(textToComplete('   ', 3, 3), null);
    assert.equal(textToComplete(' kyo', 1, 1), null);
  });

  it('is nothing for one character, which gets no suggestions', () => {
    assert.equal(textToComplete('k', 1, 1), null);
    assert.equal(textToComplete(' k ', 3, 3), null);
    // Two are enough: a word, or a field and its sign.
    assert.equal(textToComplete('ky', 2, 2), 'ky');
    assert.equal(textToComplete('f:', 2, 2), 'f:');
    // The text counts, not its last word.
    assert.equal(textToComplete('italy k', 7, 7), 'italy k');
  });

  it('is nothing when a part of the text is selected', () => {
    assert.equal(textToComplete('kyo to', 0, 3), null);
    assert.equal(textToComplete('kyo', 0, 3), null);
    // Also when the selection starts where a caret would get an answer.
    assert.equal(textToComplete('kyo to', 3, 6), null);
    assert.equal(textToComplete('kyo to', 3, 3), 'kyo');
  });
});

describe('textAfterPick', () => {
  it('writes the suggestion and puts the caret behind it', () => {
    assert.deepEqual(textAfterPick('city=Kyoto ', 'kyo', 3), {
      value: 'city=Kyoto ',
      caret: 11,
    });
  });

  it('keeps what was behind the caret', () => {
    assert.deepEqual(textAfterPick('(country:', '(cou) 2018', 4), {
      value: '(country:) 2018',
      caret: 9,
    });
  });

  it('keeps what is no space behind the caret after a finished term', () => {
    assert.deepEqual(textAfterPick('(city=Kyoto ', '(ky) 2018', 3), {
      value: '(city=Kyoto ) 2018',
      caret: 12,
    });
  });

  it('keeps the space behind the caret after a term that goes on', () => {
    assert.deepEqual(textAfterPick('country:', 'cou 2018', 3), {
      value: 'country: 2018',
      caret: 8,
    });
  });

  it('drops one space behind the caret after a finished term', () => {
    assert.deepEqual(textAfterPick('city=Kyoto ', 'kyo  2018', 3), {
      value: 'city=Kyoto  2018',
      caret: 11,
    });
    assert.deepEqual(textAfterPick('city=Kyoto ', 'kyo 2018', 3), {
      value: 'city=Kyoto 2018',
      caret: 11,
    });
  });

  it('replaces the text up to the caret, whatever its length', () => {
    assert.deepEqual(
      textAfterPick('year:2018 is:movie ', 'year:2018 is:mo', 15),
      {
        value: 'year:2018 is:movie ',
        caret: 19,
      },
    );
  });
});

describe('steppedRow', () => {
  it('goes to the next row and to the one before', () => {
    assert.equal(steppedRow(1, 4, 1), 2);
    assert.equal(steppedRow(1, 4, -1), 0);
  });

  it('goes round at the ends', () => {
    assert.equal(steppedRow(3, 4, 1), 0);
    assert.equal(steppedRow(0, 4, -1), 3);
  });

  it('starts at the first row going down, at the last going up', () => {
    assert.equal(steppedRow(null, 4, 1), 0);
    assert.equal(steppedRow(null, 4, -1), 3);
  });

  it('stays on the only row', () => {
    assert.equal(steppedRow(0, 1, 1), 0);
    assert.equal(steppedRow(0, 1, -1), 0);
  });

  it('has no row to go to in an empty list', () => {
    assert.equal(steppedRow(null, 0, 1), null);
    assert.equal(steppedRow(null, 0, -1), null);
    assert.equal(steppedRow(2, 0, 1), null);
  });
});

describe('listPlace', () => {
  /** A box 40px high and 200px from the left, in a window of 1000x800. */
  const box = (top: number, listHeight: number): Measured => ({
    boxTop: top,
    boxBottom: top + 40,
    boxLeft: 200,
    listHeight,
    windowWidth: 1000,
    windowHeight: 800,
  });

  it('puts the list under the box when it fits there', () => {
    assert.deepEqual(listPlace(box(10, 300), 8), {
      opensUp: false,
      width: 792,
      height: 742,
    });
    // The list and the margin take exactly the room under the box: the
    // list still goes under it.
    assert.equal(listPlace(box(460, 292), 8).opensUp, false);
  });

  it('puts the list over the box when it only fits there', () => {
    assert.deepEqual(listPlace(box(700, 300), 8), {
      opensUp: true,
      width: 792,
      height: 692,
    });
    assert.equal(listPlace(box(460, 293), 8).opensUp, true);
  });

  it('keeps the list under the box when there is less room over it', () => {
    // 360px under the box and 400px over it: the list goes over. With
    // 380px on both sides it stays under.
    assert.equal(listPlace(box(400, 500), 8).opensUp, true);
    assert.deepEqual(listPlace(box(380, 500), 8), {
      opensUp: false,
      width: 792,
      height: 372,
    });
  });

  it('never gives a negative room', () => {
    const outside: Measured = {
      boxTop: 790,
      boxBottom: 830,
      boxLeft: 996,
      listHeight: 100,
      windowWidth: 1000,
      windowHeight: 800,
    };
    assert.deepEqual(listPlace(outside, 8), {
      opensUp: true,
      width: 0,
      height: 782,
    });
    assert.equal(listPlace({ ...outside, boxTop: 4 }, 8).height, 0);
  });
});

describe('RememberedAnswers', () => {
  it('gives back the answer to a text, and nothing for another', () => {
    const answers = new RememberedAnswers(3);
    answers.set('ky', '<ul>ky</ul>');
    assert.equal(answers.get('ky'), '<ul>ky</ul>');
    assert.equal(answers.get('kyo'), undefined);
    assert.equal(answers.get('KY'), undefined);
  });

  it('remembers an empty answer too', () => {
    const answers = new RememberedAnswers(3);
    answers.set('zz', '');
    assert.equal(answers.get('zz'), '');
  });

  it('forgets the oldest answer for one too many', () => {
    const answers = new RememberedAnswers(2);
    answers.set('a', '1');
    answers.set('b', '2');
    answers.set('c', '3');
    assert.equal(answers.get('a'), undefined);
    assert.equal(answers.get('b'), '2');
    assert.equal(answers.get('c'), '3');
  });

  it('counts an answer that comes again as the newest', () => {
    const answers = new RememberedAnswers(2);
    answers.set('a', '1');
    answers.set('b', '2');
    answers.set('a', '1 again');
    answers.set('c', '3');
    assert.equal(answers.get('b'), undefined);
    assert.equal(answers.get('a'), '1 again');
    assert.equal(answers.get('c'), '3');
  });
});
