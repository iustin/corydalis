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

// Renders the raster icon files in assets/ from assets/favicon.svg
// using rsvg-convert (from the librsvg2-bin package). Run on demand
// (`npm run render-icons`) whenever assets/favicon.svg changes, and
// commit the updated outputs alongside it so normal builds need no
// SVG renderer.

import { execFileSync } from 'node:child_process';
import { writeFileSync } from 'node:fs';

/**
 * Lighter navy than the #1e3a5f outer ring of assets/favicon.svg, so the
 * ring stays visible as an outline on opaque home-screen tiles.
 */
const TILE_BG = '#2f5f8f';

/**
 * Packs PNG-encoded square frames into a Windows ICO binary.
 *
 * Each entry holds `{ size, data }` where `size` is in 1..256 and
 * `data` is a PNG Buffer. Modern browsers and OS icon loaders have
 * supported PNG payloads inside ICO files since Windows Vista.
 */
export function packIco(frames) {
  const headerSize = 6;
  const entrySize = 16;
  const header = Buffer.alloc(headerSize);
  header.writeUInt16LE(0, 0); // reserved
  header.writeUInt16LE(1, 2); // type: ICO
  header.writeUInt16LE(frames.length, 4);

  const entries = Buffer.alloc(entrySize * frames.length);
  let offset = headerSize + entries.length;
  for (let i = 0; i < frames.length; i++) {
    const { size, data } = frames[i];
    if (!Number.isInteger(size) || size < 1 || size > 256) {
      throw new RangeError(`ICO frame size must be in 1..256, got ${size}`);
    }
    const dim = size === 256 ? 0 : size;
    const pos = i * entrySize;
    entries.writeUInt8(dim, pos); // width
    entries.writeUInt8(dim, pos + 1); // height
    entries.writeUInt8(0, pos + 2); // palette color count
    entries.writeUInt8(0, pos + 3); // reserved
    entries.writeUInt16LE(1, pos + 4); // color planes
    entries.writeUInt16LE(32, pos + 6); // bits per pixel
    entries.writeUInt32LE(data.length, pos + 8); // payload size
    entries.writeUInt32LE(offset, pos + 12); // payload offset
    offset += data.length;
  }

  return Buffer.concat([header, entries, ...frames.map((f) => f.data)]);
}

/** Runs rsvg-convert on `svgPath`, returning its PNG stdout Buffer. */
function renderSvg(svgPath, args) {
  try {
    return execFileSync('rsvg-convert', [...args, svgPath], {
      stdio: ['ignore', 'pipe', 'pipe'],
    });
  } catch (err) {
    if (err.code === 'ENOENT') {
      throw new Error(
        'rsvg-convert not found; install librsvg2-bin to render icons',
        { cause: err },
      );
    }
    throw err;
  }
}

/**
 * Renders an icon centered inside a larger opaque square tile (for iOS
 * apple-touch-icon and Android maskable icons).
 */
function renderPaddedTile(svgPath, tileSize, iconSize) {
  const pad = Math.floor((tileSize - iconSize) / 2);
  return renderSvg(svgPath, [
    `--background-color=${TILE_BG}`,
    `--page-width=${tileSize}`,
    `--page-height=${tileSize}`,
    `--left=${pad}`,
    `--top=${pad}`,
    '-w',
    String(iconSize),
    '-h',
    String(iconSize),
  ]);
}

/** Renders all raster icon assets in `dir` from `${dir}/favicon.svg`. */
export function renderIcons(dir = 'assets') {
  const svgPath = `${dir}/favicon.svg`;

  const icoFrames = [16, 32].map((size) => ({
    size,
    data: renderSvg(svgPath, ['-w', String(size), '-h', String(size)]),
  }));
  writeFileSync(`${dir}/favicon.ico`, packIco(icoFrames));

  writeFileSync(
    `${dir}/apple-touch-icon.png`,
    renderPaddedTile(svgPath, 180, 156),
  );
  writeFileSync(
    `${dir}/icon-192.png`,
    renderSvg(svgPath, ['-w', '192', '-h', '192']),
  );
  writeFileSync(
    `${dir}/icon-512.png`,
    renderSvg(svgPath, ['-w', '512', '-h', '512']),
  );
  writeFileSync(
    `${dir}/icon-512-maskable.png`,
    renderPaddedTile(svgPath, 512, 410),
  );
}

if (import.meta.main) {
  renderIcons();
}
