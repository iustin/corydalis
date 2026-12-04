// Copyright (C) 2013 Iustin Pop
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.

import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { describe, it } from 'node:test';

import { packIco } from './render-icons.js';

const PNG_MAGIC = Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]);

describe('packIco', () => {
  it('writes a valid ICO header, directory entries, and contiguous payloads', () => {
    const frame16 = Buffer.from('frame-16-payload');
    const frame32 = Buffer.from('frame-32-longer-payload');
    const ico = packIco([
      { size: 16, data: frame16 },
      { size: 32, data: frame32 },
    ]);

    // 6-byte ICONDIR header
    assert.equal(ico.readUInt16LE(0), 0); // reserved
    assert.equal(ico.readUInt16LE(2), 1); // type: ICO
    assert.equal(ico.readUInt16LE(4), 2); // image count

    const dataStart = 6 + 2 * 16;

    // Entry 0 (16x16)
    assert.equal(ico.readUInt8(6), 16);
    assert.equal(ico.readUInt8(7), 16);
    assert.equal(ico.readUInt16LE(10), 1); // color planes
    assert.equal(ico.readUInt16LE(12), 32); // bpp
    assert.equal(ico.readUInt32LE(14), frame16.length);
    assert.equal(ico.readUInt32LE(18), dataStart);

    // Entry 1 (32x32)
    const entry1 = 6 + 16;
    assert.equal(ico.readUInt8(entry1), 32);
    assert.equal(ico.readUInt8(entry1 + 1), 32);
    assert.equal(ico.readUInt32LE(entry1 + 8), frame32.length);
    assert.equal(ico.readUInt32LE(entry1 + 12), dataStart + frame16.length);

    // Payloads at recorded offsets
    assert.deepEqual(
      ico.subarray(dataStart, dataStart + frame16.length),
      frame16,
    );
    assert.deepEqual(ico.subarray(dataStart + frame16.length), frame32);
  });

  it('encodes 256x256 dimensions as 0 per the ICO specification', () => {
    const payload = Buffer.from([1, 2, 3, 4]);
    const ico = packIco([{ size: 256, data: payload }]);
    assert.equal(ico.readUInt8(6), 0);
    assert.equal(ico.readUInt8(7), 0);
    assert.equal(ico.readUInt32LE(14), payload.length);
    assert.equal(ico.readUInt32LE(18), 6 + 16);
  });

  it('rejects frame sizes outside 1..256 or non-integers', () => {
    const payload = Buffer.from([0]);
    for (const badSize of [0, -16, 257, 16.5, Number.NaN]) {
      assert.throws(
        () => packIco([{ size: badSize, data: payload }]),
        (err) => {
          assert(err instanceof RangeError);
          assert(err.message.includes('1..256'));
          assert(err.message.includes(String(badSize)));
          return true;
        },
      );
    }
  });
});

describe('assets/favicon.ico', () => {
  it('contains valid 16x16 and 32x32 PNG frames', () => {
    const ico = readFileSync('assets/favicon.ico');
    assert.equal(ico.readUInt16LE(0), 0);
    assert.equal(ico.readUInt16LE(2), 1);
    assert.equal(ico.readUInt16LE(4), 2);

    const sizes = [];
    for (let i = 0; i < 2; i++) {
      const pos = 6 + i * 16;
      const width = ico.readUInt8(pos);
      const height = ico.readUInt8(pos + 1);
      const length = ico.readUInt32LE(pos + 8);
      const offset = ico.readUInt32LE(pos + 12);
      assert.equal(width, height);
      sizes.push(width);
      const payload = ico.subarray(offset, offset + length);
      assert.equal(payload.length, length);
      assert.deepEqual(payload.subarray(0, PNG_MAGIC.length), PNG_MAGIC);
    }
    assert.deepEqual(sizes, [16, 32]);
  });
});
