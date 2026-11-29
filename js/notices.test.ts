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
import { describe, it, mock } from 'node:test';

import { JSDOM } from 'jsdom';

import { parseNotices, showPageNotices } from './notices.ts';
import type { ToastKind } from './toast.ts';

describe('parseNotices', () => {
  it('parses the notices in order', () => {
    assert.deepEqual(
      parseNotices(
        '[{"kind":"warning","text":"a"},{"kind":"success","text":"b"}]',
      ),
      [
        { kind: 'warning', text: 'a' },
        { kind: 'success', text: 'b' },
      ],
    );
  });
  it('returns nothing without notices', () => {
    assert.deepEqual(parseNotices(null), []);
    assert.deepEqual(parseNotices(''), []);
    assert.deepEqual(parseNotices('[]'), []);
  });
  it('defaults to info for a missing or unknown kind', () => {
    assert.deepEqual(parseNotices('[{"text":"a"},{"kind":"x","text":"b"}]'), [
      { kind: 'info', text: 'a' },
      { kind: 'info', text: 'b' },
    ]);
  });
  it('skips what is not a notice, keeping the others', (t) => {
    const error = t.mock.method(console, 'error', () => {});
    assert.deepEqual(
      parseNotices('[1, null, {"kind":"info"}, {"text":"ok"}, {"text":2}]'),
      [{ kind: 'info', text: 'ok' }],
    );
    assert.equal(error.mock.callCount(), 4);
  });
  for (const json of ['not json', '{"text":"a"}', '"a"']) {
    it(`returns nothing for invalid notices: ${json}`, (t) => {
      const error = t.mock.method(console, 'error', () => {});
      assert.deepEqual(parseNotices(json), []);
      assert.equal(error.mock.callCount(), 1);
    });
  }
});

describe('showPageNotices', () => {
  function pageWith(container: string): Document {
    return new JSDOM(`<body>${container}</body>`).window.document;
  }

  it('shows the notices of the toast container', () => {
    const doc = pageWith(
      `<div id="toast-container" data-notices='[{"kind":"warning","text":"Skipped"},{"kind":"danger","text":"<b>x</b>"}]'></div>`,
    );
    const shown: [string, ToastKind][] = [];
    const count = showPageNotices(
      (text, kind) => shown.push([text, kind]),
      doc,
    );
    assert.equal(count, 2);
    assert.deepEqual(shown, [
      ['Skipped', 'warning'],
      ['<b>x</b>', 'danger'],
    ]);
  });
  it('shows nothing without notices', () => {
    const notify = mock.fn();
    assert.equal(
      showPageNotices(notify, pageWith('<div id="toast-container"></div>')),
      0,
    );
    assert.equal(
      showPageNotices(
        notify,
        pageWith(`<div id="toast-container" data-notices="[]"></div>`),
      ),
      0,
    );
    assert.equal(showPageNotices(notify, pageWith('')), 0);
    assert.equal(notify.mock.callCount(), 0);
  });
});
