# Preview sizes: a srcset everywhere, no browsing size

Date: 2026-12-06. Status: accepted.

## Context

Corydalis builds smaller versions of each picture (previews), limited
on their longest side to configured sizes: the thumbnail size
(`thumbnailsize`), the browsing size (`browsingsize`, 1,024 in the
sample configuration), the automatic sizes (`autoimgsizes`, built at each rescan,
the other two added to them) and the on-demand sizes
(`demandimgsizes`, built when first asked for).

The browsing size was the one size several pages used directly:

- the image grid's `src`, and the smallest preview its `srcset` offered
  ([Image grid in justified rows](2026-11-28-image-grid-rows.md)); a
  picture of unknown dimensions had only that;
- every folder cover of the folders list: tiles of about 280 CSS
  pixels, and the four covers of a month's folded folders, each a
  quarter of a tile;
- until the table thumbnails, the small pictures of two lists ([Thumbnails
  for the lists of pictures](2026-12-06-table-thumbnails.md)).

So nothing on these pages loaded less than a 1,024 pixel preview,
however small it was shown, and the next size up was 1,920: measured
in Chromium with the grid's own `sizes` and `srcset`, screens of
normal density always loaded 1,024 for the grid (more than a typical
picture is shown at: 675 CSS pixels for a 3:2 one), and laptops of twice the density or phones
loaded 1,920 where about 1,350 was needed.

## Decision

- **The pictures of the image grid and the covers of the folders list
  get a `srcset` of all the automatic sizes**, the thumbnail's
  included (no longer padded, so it has the picture's shape), and the
  browser loads the smallest one that is sharp. One function builds
  these attributes (`previewAttrs`). The tables keep a single small
  picture, the thumbnail, and the viewer asks for its own size.
- **The covers' `sizes` follow the style sheet** (`coverSizes`). A
  cover's picture fills its box and is cropped to it, so it is shown
  as tall as the box, and as wide as the box's height times the wider
  of the box's and the picture's aspect ratios. A tile is as tall as
  its row (`min(10vw, 150px)`), stretched like the grid's rows, and
  at least as wide as tall; a mosaic's covers are half as tall, with
  the mosaic's 1.6; on phones, tiles are 3:2, two per row. The
  estimate takes the rows at their upper bound in pixels: in windows
  narrower than 1,500 pixels they are lower, so the browser may load
  one size larger than needed there, never a softer one. That keeps
  the estimate to one line and a table of three boxes; matching the
  style sheet's `vw` too would state it twice. The filtered view shows
  the covers about a third larger (rows of `min(13vw, 200px)`): the
  covers of folded folders are hidden until a filter shows them, so
  they are only ever loaded there, and get that view's estimate. Other
  covers keep the first estimate, as they are usually loaded before a
  filter is used; one first scrolled to in the filtered view gets a
  preview chosen for about three quarters of its width. The row
  heights stay in the style sheet, which switches them for the
  filtered view, with comments pointing to the server's copies, and a
  test checks that both have the same numbers.
- **Pictures of unknown dimensions** get a `srcset` too, taking the
  picture to be square: each preview is then as wide as its size. The
  `sizes` use the style sheet's default aspect ratio for them (3:2).
  In the image grid, whose script gives such a picture its real shape
  once it loads, a landscape up to 3:2 gets the preview it needs, a
  portrait one a size larger, and a wider picture less than it needs.
  A cover keeps the 3:2 box, so a portrait there, filling its width,
  gets less than it needs. Such pictures are rare (the metadata of
  nearly every picture has its dimensions).
- **The `src`** is the middle preview offered: browsers ignore it when
  the `srcset` gives widths, so it only matters to the others.
- **`browsingsize` is deprecated.** The settings parser ignores keys it
  doesn't know, and the old sample listed only 1,920 and 2,560 in
  `autoimgsizes`, relying on the browsing size for 1,024: dropping the
  key would silently remove that size from such sites, and their pages
  would load 1,920s. So for about six months (several releases) the
  key is optional, still added to the automatic sizes when given, and
  reported as a configuration warning (`browsingSizeWarning`), saying
  to move its value to `autoimgsizes`; a later release drops it.
- **The sample's automatic sizes are 512, 720, 1,024, 1,440, 1,920 and
  2,560**, each 1.33 to 1.41 times the one below (see "Step size"
  below; the two largest steps are 4/3, keeping 1,920 and 2,560),
  with a second set for less storage, 512, 1,024 and 2,560. The test
  settings use the default set.
- **Sizes above 2,560 stay on demand.** Only the viewer asks for them,
  for its canvas in device pixels: about 3,840 on a 4K screen, 5,120 on
  a 5K one at twice the density. The sample says when to build 3,840
  ahead of time (mostly 4K screens, cheap storage: it alone takes
  about as much as the default automatic sizes together) and to add
  5,120 for 5K screens, which otherwise get 7,680.

## Step size

JPEG bytes grow about with the number of pixels, so with the square of
the longest side. If each size is r times the one below, a browser
needing just over one size gets the next: up to r² the bytes it needs,
and (r² − 1) / (2 ln r) on average (if the sizes needed are spread
evenly on a logarithmic scale); all the sizes together take at most
about 1 / (1 − 1/r²) of the largest.

| Step ratio | Worst overshoot | Average overshoot | All sizes, vs the largest |
|------------|-----------------|-------------------|---------------------------|
| 2          | 4×              | 2.2×              | 1.3×                      |
| √2         | 2×              | 1.44×             | 2×                        |
| 1.25       | 1.56×           | 1.26×             | 2.8×                      |

A ratio of √2 is the usual balance: each step doubles the bytes. The
old step from 1,024 to 1,920 was 1.9; the default set's steps are 1.41
up to 1,440 and 1.33 above (1.8 times the bytes), and it takes 2.16
times its largest size. Counting storage in pixels per
picture, with the old 1,024 + 1,920 + 2,560 as 1: the default set
takes about 1.25, the smaller set about 0.7. Nearly all of it is in
the largest sizes: in the default set, 2,560 alone is 46% and 1,920
26%, while 512 and 720 together are about 5.5%. So a set saves
storage by having fewer large sizes, not fewer small ones.

What the browser gets with each set, for some typical needs (in
brackets, the pixels loaded over the pixels needed):

| Use, and what it needs       | Default set     | Smaller set     |
|------------------------------|-----------------|-----------------|
| Grid at 1×, 675              | 720 (1.1×)      | 1,024 (2.3×)    |
| Grid at 2×, 1,350            | 1,440 (1.1×)    | 2,560 (3.6×)    |
| Typical cover tile at 2×, 560| 720 (1.7×)      | 1,024 (3.3×)    |
| Mosaic cover at 2×, 300      | 512 (2.9×)      | 512 (2.9×)      |
| Mosaic cover at 1×, 150      | 192 thumbnail (1.6×) | 192 thumbnail (1.6×) |
| Viewer, full HD at 1×, 1,920 | 1,920 (1×)      | 2,560 (1.8×)    |

## Alternatives

- **Keeping the browsing size, and adding 1,440.** Fixes the jump on
  high-density screens, but every grid picture and cover still loads
  at least 1,024.
- **A small fixed size (e.g. 512) for the covers.** Simpler, but too
  small for tiles on high-density screens and too large for a mosaic
  on others; a `srcset` fits both.
- **A fixed `sizes` per kind of cover** (e.g. 280 pixels for a tile,
  the width of a 3:2 one). Simplest to read, but a square or portrait
  tile (about 190 pixels) then loads one size too large, and a 3:1
  panorama (about 560) one or two sizes too small: soft on a screen of
  twice the density, where panoramas are noticed most.
- **`sizes="auto"`**, which lets the browser use the laid-out width of
  a lazily loaded picture. It gives the box's width, not the width a
  cropped wide picture is shown at, and browsers without it still need
  an estimate.
- **Dropping `browsingsize` at once.** Silently loses a size on sites
  whose configuration relied on it (see above).
- **A smaller set of 512, 1,024 and 2,048** (steps of 2, half the old
  storage). The largest pre-built size would no longer cover a
  full-screen viewer on a 1440p screen, and the storage saved is mostly
  the 2,560 the sample's smaller set keeps.
- **Building 3,840 ahead of time by default.** No wait on a picture's
  first view on a 4K screen, but about 1.3 times the old three sizes'
  storage for that size alone.

## Consequences

- Grids and the folders list load much less: a mosaic's four covers
  load thumbnails or 512s instead of four 1,024s, a typical tile a 512
  (or a 720 on a screen of twice the density), and the grid on a high-density laptop 1,440s instead of
  1,920s.
- A site that takes the new default builds three more previews per
  picture at the next rescan, about a quarter more storage than the old
  three sizes; the smaller set takes about 0.7 of it.
- A site keeping `browsingsize` gets a configuration warning until it
  moves the value to `autoimgsizes`; a later release, in about six
  months, ignores the key.
- Config holds the browsing size as a `Maybe`, which changed the
  repository cache's shape (its version pin), so the first start after
  upgrading scans the library again.
- The covers' `sizes` repeat the style sheet's numbers; a change to the
  cover rows needs both, as for the grid.
