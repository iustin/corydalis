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
  EVENTS,
  counted,
  describeMatches,
  filterWords,
  groupOfFragment,
  isFiltering,
  matchesFolder,
  normalise,
} from './folders-logic.ts';

const filter = (text: string, ...kinds: string[]) => ({
  words: filterWords(text),
  kinds: new Set(kinds),
});

describe('normalise', () => {
  it('drops the case of the letters', () => {
    assert.equal(normalise('Zürich HB'), 'zurich hb');
  });

  it('drops the accents, composed or not', () => {
    assert.equal(normalise('Crème brûlée'), 'creme brulee');
    assert.equal(normalise('Crème'), 'creme');
    assert.equal(normalise('București'), 'bucuresti');
  });

  it('keeps digits, punctuation and other scripts', () => {
    assert.equal(normalise('2024-03-09 Ski_trip'), '2024-03-09 ski_trip');
    assert.equal(normalise('東京'), '東京');
  });

  it('folds the letters that have no accent to drop to plain letters', () => {
    assert.equal(normalise('Tromsø'), 'tromso');
    assert.equal(normalise('Łódź'), 'lodz');
    assert.equal(normalise('Ærø'), 'aero');
    assert.equal(normalise('Þingvellir'), 'thingvellir');
    assert.equal(normalise('Straße'), 'strasse');
    assert.equal(normalise('İstanbul'), 'istanbul');
    assert.equal(normalise('Diyarbakır'), 'diyarbakir');
    assert.equal(normalise('Đakovo'), 'dakovo');
    assert.equal(normalise('Seyðisfjörður'), 'seydisfjordur');
    assert.equal(normalise('Ħamrun'), 'hamrun');
    assert.equal(normalise('Œuvre'), 'oeuvre');
  });

  it('folds the letters that lowering the case leaves', () => {
    // A sigma at the end of a word, and a long s.
    assert.equal(normalise('ΝΙΚΟΣ'), normalise('νικοσ'));
    assert.equal(normalise('ΝΙΚΟΣΙΑ').startsWith(normalise('ΝΙΚΟΣ')), true);
    assert.equal(normalise('Waſſer'), 'wasser');
  });

  it('keeps the marks that are no accents, joined to their letters', () => {
    assert.equal(normalise('が'), 'が');
    assert.notEqual(normalise('が'), normalise('か'));
    // The kana ka and the combining voiced mark.
    assert.equal(normalise('か\u3099'), 'が');
    assert.notEqual(normalise('की'), normalise('का'));
  });
});

describe('filterWords', () => {
  it('splits the text at spaces, normalising the words', () => {
    assert.deepEqual(filterWords('  Zürich   2024 '), ['zurich', '2024']);
  });

  it('gives no words for an empty or blank text', () => {
    assert.deepEqual(filterWords(''), []);
    assert.deepEqual(filterWords(' \t '), []);
  });
});

describe('isFiltering', () => {
  it('is false without words and kinds', () => {
    assert.equal(isFiltering(filter('')), false);
    assert.equal(isFiltering(filter('  ')), false);
  });

  it('is true with a word or a kind', () => {
    assert.equal(isFiltering(filter('a')), true);
    assert.equal(isFiltering(filter('', 'getaway')), true);
  });
});

describe('matchesFolder', () => {
  const name = normalise('2024-03-09 Zürich ski trip');

  it('matches any folder when nothing is set', () => {
    assert.equal(matchesFolder(filter(''), name, 'day-to-day'), true);
  });

  it('finds a word anywhere in the name', () => {
    assert.equal(matchesFolder(filter('ski'), name, 'day-to-day'), true);
    assert.equal(matchesFolder(filter('03-09'), name, 'day-to-day'), true);
    assert.equal(matchesFolder(filter('rich'), name, 'day-to-day'), true);
    assert.equal(matchesFolder(filter('hike'), name, 'day-to-day'), false);
  });

  it('ignores the case and the accents on both sides', () => {
    assert.equal(matchesFolder(filter('ZURICH'), name, 'day-to-day'), true);
    assert.equal(matchesFolder(filter('zürich'), name, 'day-to-day'), true);
    assert.equal(
      matchesFolder(filter('zürich'), normalise('Zurich'), 'day-to-day'),
      true,
    );
  });

  it('needs all the words, in any order', () => {
    assert.equal(matchesFolder(filter('trip 2024'), name, 'day-to-day'), true);
    assert.equal(matchesFolder(filter('trip 2023'), name, 'day-to-day'), false);
  });

  it('matches a folder of any of the kinds', () => {
    const kinds = filter('', 'getaway', 'birthday');
    assert.equal(matchesFolder(kinds, name, 'getaway'), true);
    assert.equal(matchesFolder(kinds, name, 'birthday'), true);
    assert.equal(matchesFolder(kinds, name, 'day-to-day'), false);
  });

  it('needs both the kind and the words', () => {
    assert.equal(
      matchesFolder(filter('ski', 'getaway'), name, 'getaway'),
      true,
    );
    assert.equal(
      matchesFolder(filter('ski', 'getaway'), name, 'day-to-day'),
      false,
    );
    assert.equal(
      matchesFolder(filter('hike', 'getaway'), name, 'getaway'),
      false,
    );
  });
});

describe('describeMatches', () => {
  it('counts the folders shown, of all, and their pictures', () => {
    assert.equal(
      describeMatches(12, 1403, 2345),
      '12 of 1,403 folders · 2,345 pictures',
    );
  });

  it('uses the singular for one', () => {
    assert.equal(describeMatches(1, 1, 1), '1 of 1 folder · 1 picture');
  });

  it('says so when nothing matches', () => {
    assert.equal(describeMatches(0, 403, 0), 'No match among 403 folders');
    assert.equal(describeMatches(0, 1, 0), 'No match among 1 folder');
  });
});

describe('describeMatches for events', () => {
  it('names what the page filters', () => {
    assert.equal(
      describeMatches(2, 29, 106, EVENTS),
      '2 of 29 events · 106 pictures',
    );
    assert.equal(describeMatches(0, 1, 0, EVENTS), 'No match among 1 event');
  });
});

describe('counted', () => {
  it('gives the number with its noun', () => {
    assert.equal(counted(1, EVENTS), '1 event');
    assert.equal(counted(1200, EVENTS), '1,200 events');
    assert.equal(counted(0, EVENTS), '0 events');
  });
});

describe('groupOfFragment', () => {
  it('finds the folders of a month', () => {
    const group = groupOfFragment('#m2024-03');
    assert.ok(group);
    assert.equal(group('2024-03'), true);
    assert.equal(group('2024-04'), false);
    assert.equal(group('2023-03'), false);
    assert.equal(group(''), false);
  });

  it('finds the folders of a year', () => {
    const group = groupOfFragment('#y2024');
    assert.ok(group);
    assert.equal(group('2024-01'), true);
    assert.equal(group('2024-12'), true);
    assert.equal(group('2023-12'), false);
    assert.equal(group('20240-01'), false);
    assert.equal(group(''), false);
  });

  it('takes a year of any number of digits', () => {
    const month = groupOfFragment('#m987-03');
    assert.ok(month);
    assert.equal(month('987-03'), true);
    assert.equal(month('1987-03'), false);
    const year = groupOfFragment('#y987');
    assert.ok(year);
    assert.equal(year('987-12'), true);
    assert.equal(year('1987-12'), false);
  });

  it('gives nothing for other fragments', () => {
    assert.equal(groupOfFragment(''), null);
    assert.equal(groupOfFragment('#'), null);
    assert.equal(groupOfFragment('#m2024'), null);
    assert.equal(groupOfFragment('#m2024-3'), null);
    assert.equal(groupOfFragment('#y'), null);
    assert.equal(groupOfFragment('#y-24'), null);
    assert.equal(groupOfFragment('#folderlist'), null);
    assert.equal(groupOfFragment('m2024-03'), null);
  });
});
