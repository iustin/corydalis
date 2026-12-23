# The image grid: rows laid out by the style sheet

Date: 2026-11-28. Status: accepted, in [PR
#117](https://github.com/iustin/corydalis/pull/117).

## Context

The browse mode (`/search/images/grid`) shows the pictures of a search
as a grid of previews, loading further pages on scrolling (the
Infinite Scroll library). The grid was a Masonry layout: columns of
equal width (one, two or three, by the width of the window), each
picture placed in the shortest column, and laid out again as each
picture loaded (the imagesLoaded library).

It had three problems:

- **White space next to the pictures.** The grid shows the preview of
  the browsing size (`browsingsize`, 1024 pixels by default), which
  bounds the longest side, and the style sheet only limited the width
  of a picture to its column's, it didn't stretch it. At three columns
  on a window 2,560 pixels wide a column is about 840 pixels, and the
  preview of a portrait picture with 3:2 sides is 683 pixels wide, so
  each one had some 160 pixels of white next to it; a landscape
  picture, 1024 pixels wide, filled its column. A stretch of pictures
  of one format looked fine, a mix didn't.
- **The order.** Placing each picture in the shortest column doesn't
  keep the order of the search: with mixed formats, a later picture
  ends up above an earlier one.
- **The layout moved while loading.** The page didn't know the
  dimensions of a picture before it loaded, so every picture loading
  moved the ones after it.

The previews were also always the browsing size, however large the
picture was shown.

And there was no way back up: the address followed the scrolling
(`/search/images/grid/12` at the thirteenth page), but the server
answered an address with that page alone, and the library only adds
pages after the one it started with. So reloading the grid, or coming
back to it from a picture, showed it from that page on, with a link to
the first page as the only way to the pictures above.

## Decision

The grid is rows of pictures of equal height, in order, each picture
whole and as wide as its aspect ratio asks for (often called justified
rows), laid out by the style sheet alone:

- the server gives each item its aspect ratio (the `--ar` custom
  property), from the width, height and orientation in the picture's
  metadata, which the repository already has;
- the grid is a wrapping flex container; an item's base width is its
  aspect ratio times the target row height, it grows in proportion to
  its aspect ratio, and its height follows from its width
  (`aspect-ratio`). So the browser fills each row with as many
  pictures as fit at the target height, then stretches them to fill
  the row, which keeps them equally tall;
- an empty last element with a very large growth takes the free space
  of the last row, so that its pictures aren't stretched;
- a picture is never wider than its aspect ratio times a limit (twice
  the target row height or, if larger, half the height of the window),
  so that a picture alone in a row doesn't fill it; such a row is
  centred;
- the target row height is a fifth of the window's width, at most 360
  pixels;
- the grid has no frame, and the pictures are as far from each other
  as from the sides of the page (half of Bootstrap's gutter, 10.5
  pixels at the page's font size), and the grid as far from the text
  above it; the corners of the pictures are rounded a little (4
  pixels), as everything else on the page has rounded corners, but
  less than the cards (5.25 pixels), which looked wrong on pictures;
- in a window narrower than 576 pixels (a phone; the width is
  Bootstrap's `sm` breakpoint) there are no rows: the grid is a
  column, every picture as wide as the screen, as in the single
  column the old grid had there; a picture takes at most four fifths
  of the window's height, and is centred if that makes it narrower;
- the aspect ratio of an item is kept between 1:5 and 12:1, so that a
  very tall picture (a screenshot of a whole page) isn't a sliver, nor
  a very wide one a line; such a picture is cropped;
- a small script corrects the aspect ratio of an item once its picture
  has loaded, if the metadata was missing or wrong (the style sheet
  assumes 3:2 until then);
- each picture offers the previews from the browsing size up (`srcset`
  and `sizes`), so that the browser picks a larger one when the
  picture is shown wider than the browsing size, e.g. on a
  high-density screen (changed on 2026-12-06: every automatic size,
  the thumbnail's included, and pictures of unknown dimensions too;
  see [Preview sizes: a srcset everywhere, no browsing
  size](2026-12-06-preview-sizes.md));
- the script fetches the further pages itself, adds them to the grid
  and shows the loading, last page and error messages (changed on
  2026-12-23, see [below](#further-pages-as-json-2026-12-23); Infinite
  Scroll did that until then);
- the script asks for another page whenever less than two window
  heights of the grid are left below the window: on scrolling, at the
  start, after a page is added, when a picture loads (its item can
  change shape), and when the window changes size. This costs little,
  as a page is only its HTML until its pictures come near the window,
  and the request for a page can take a while (see the measurements);
- the server answers a browser with all the pages up to the one in the
  address, so a reload, or coming back, has what was there, and the
  browser puts it where it was: the rows have their place without the
  pictures, which are only loaded near the window. The script still
  gets one page per request, to add to the ones it has, from an
  address of its own (`/search/images/grid-page/N`, with the same
  search), which the server tells it. A first version used the
  grid's address for both, with a request header (`X-Requested-With:
  XMLHttpRequest`) for the script's, named in `Vary`: an answer that
  depends on a header is easy to get wrong (some browsers embedded in
  applications send that header with every request, with their own
  value; a cache or proxy could give one answer for the other), and a
  page whose script didn't send it (an old one, kept by a development
  server) got all the pages each time, and added the first ones again
  and again. With two addresses, the browser never loads the script's
  as a document, and the script never asks for the grid's. The script
  keeps the grid's address in the address bar, for the pages it adds
  too;
- the script keeps the address itself, at the last page that has
  reached the window (replacing the entry in the history, 150 ms
  after the scrolling starts and at most that often while it goes on,
  and right away on a click, which can leave the page before that),
  in both directions. A first version waited for the scrolling to
  pause, so a picture tapped while the scrolling was still slowing
  down left the address a page behind;
- Masonry and imagesLoaded are gone.

### Further pages as JSON (2026-12-23)

The script's request for a further page is a request for JSON, answered
with the page's items as HTML (`html`) and the address of the page
after it (`next`, null after the last one). The document gives the
address of the first further page. The parts of a page that change
during a scan are sent the same way (see [Following a rescan without
reloading pages](2026-11-29-live-rescan-status.md)): the server
renders all the HTML, and the JSON around it tells the script what it
has to know.

Until then, the reply was a whole HTML page, in which Infinite Scroll
looked for the grid's items and for a link to the next page. Without a
login, a request for a page is redirected to the login page, and its
address is remembered as the place to go to after the login, which is
wrong for a request of a script. The server had an exception for such
requests, and the script one for redirects. A request for JSON needs
neither: Yesod answers it with 401.

Infinite Scroll went with the HTML replies: it can read JSON, but then
leaves adding the items to the script. The script already decided when
to load a page and kept the address itself, as the library's options
for both didn't fit (it loads at a distance in pixels from the end of
the grid, and its history takes the document it started with as one
page). What was left of the library is a request, adding the items,
and showing one of three messages. The script of the grid page shrank
from 49 to 32 KB (16 to 11 KB compressed).

## Alternatives

**Stretching the pictures to the width of the Masonry columns.** A
one-line change that removes the white space, at the cost of
upscaling portrait previews (by about a quarter at three columns)
unless larger previews are offered too. Rejected as it keeps the other
two problems, and portraits become very tall: a column 840 pixels wide
gives a portrait 1,260 pixels high, most of the window for one
picture.

**Columns with a fixed picture height, cropping the pictures.** Tidy,
and common in photo applications' overviews, but browsing here is for
looking at the pictures, and a cropped panorama or portrait says
little about the picture.

**Rows on phones too.** The first version used the same rule at all
widths, with a lower bound of 110 pixels on the row height: two or
three pictures per row on a phone. Rejected on seeing it: pictures
that small show too little, and one picture per row, as before, is
better there. A middle way (rows half the window's width high, so
that landscape pictures get a row each and portrait ones go two per
row) was rejected as well: the size of a portrait picture would depend
on its neighbour, and a paired one gets half the area of a landscape
one. One picture per row was itself first done with rows, the target
row height being the window's width; a column replaced that, as rows
don't stretch the last picture (a portrait one at the end of the grid
was 260 pixels wide of 369, at the left), and two very narrow pictures
still shared a row.

**Justified rows computed by a script.** The script chooses the breaks
between rows and gives every row the exact height at which it fills
the width (as the well-known photo sites do); it can also balance the
rows, so that they are all close to the target. The style sheet can't:
it breaks a row when the next picture doesn't fit at the target
height, so a row is stretched by up to the width of the picture that
didn't fit. Rejected for now for its cost: a layout pass on every
resize and every page loaded, which has to agree with the server about
sizes, against no layout script at all. It can replace the style sheet's
layout later without changing what the server sends, as it needs the
same aspect ratios.

**Other space between the pictures.** The old grid had none: the
pictures touched, inside a card (a frame). The first version of the
rows kept the card and put 4 pixels between the pictures and around
them. Rejected on seeing it on a phone: with one picture per row, a
thin line between the pictures, next to the much wider margin on the
sides (the page's, plus the card's), looks like a mistake in the
layout, not a choice. Larger space in the card (8 or 12 pixels,
between and around the pictures) is even, but narrows the pictures on
a phone by twice that, and is a frame within the page's margin.

**Earlier pages loaded on scrolling up.** What an endless list usually
does, and it keeps the documents small. Rejected: Infinite Scroll,
used at the time, doesn't do it, so it is our own loader for the other
direction (some 150 to 200 lines with the messages and the errors);
the rows run across the pages, so pictures added above regroup every
row below, including the ones being looked at, unless each page ends
its row (a visible seam); and a reload still starts at the top of the
page in the address, not where the window was. It can be added if the
long documents ever cost too much.

**The address staying at the first page.** A one-line change (Infinite
Scroll's history option off): a reload starts from the first picture.
Rejected as it loses the place, in a search of hundreds of pictures.

**CSS grid, or CSS multi-column layout.** A grid with fixed tracks
crops or leaves space, as pictures don't fit a track size; columns
filled top to bottom (multi-column) keep no reading order across the
page, and don't work with pages appended at the end. (A native masonry
layout in CSS, not yet usable across browsers, would still have the
order problem.)

## Measurements

Measured with the pull request's code, in Chromium (Playwright), on a
test library of 213 generated pictures of mixed formats (3:2 and 4:3
in both orientations, squares, 16:9 and 3:1 panoramas), 3,000 pixels on
the longest side; first page of the search for all pictures (16
pictures), plus three more pages loaded by scrolling:

| Window | Target row height | Heights of the first rows | Pictures per row |
|---|---|---|---|
| 2560 × 1440 | 360 | 370, 399, 370 | 5, 4, 5 |
| 1440 × 900 (2x) | 288 | 370, 295, 311, 370, 295 | 4, 2, 3, 4, 2 |
| 820 × 1180 (2x) | 164 | 205, 165, 173, 205, 165 | 4, 2, 3, 4, 2 |
| 390 × 844 (3x) | none (a column) | 492, 369, 277, 553, 123, 208, 246 | 1, 1, 1, 1, 1, 1, 1 |

The last row of the grid isn't counted. Every full row filled the
width to the pixel, no picture was cropped (the box of each picture
within 3% of its own proportions), and the order in the page was the
order of the search, in all four windows. On the phone, every picture
is 369 pixels wide: from a 3:1 panorama, 123 pixels high, to a 2:3
portrait, 553 pixels high.

The previews picked by the browser, for the configured sizes 1024,
1920 and 2560: the 1024 one for every picture shown up to about 700
pixels wide at 1x, the 1920 one for a panorama 1,110 pixels wide at
1x, and the 2560 one for a panorama 884 pixels wide at 2x.

Loading a further page, scrolling fast through the same library
(1440 × 900 at 2x, the server on the same machine, HTTP/1.1): with the
previews built, the request for a page took 3 to 5 ms. With none built,
the server still answered in 5 to 35 ms, but the request first waited
0.8 to 2 s in the browser for a connection: a browser opens six per
host, and the requests for the pictures coming into view held them
all, each waiting for its preview. Asking for a page 400 pixels before
the end, the scrolling stopped there for that long; hence asking two
window heights ahead. Giving the pictures a low priority
(`fetchpriority`) changed nothing: the page still waits for one of six
slow answers. HTTP/2 has no such limit.

Reloading at a later page, with the sample library of the end-to-end
tests (120 pictures, pages of 16, 1280 × 900): scrolled to the sixth
page, the reloaded document had its six pages (96 pictures), the same
scroll offset to the pixel and the same picture at the top of the
window; the same after leaving the page and coming back.

The cost of a long document, on the library of mixed formats (213
pictures, two preview sizes besides the browsing one): 634 bytes of
HTML per picture, about 40 as sent (gzip; the generated names compress
better than real ones will), and 27 ms on the server for the 213, in a
build without optimisation. Laying out the grid, with its items copied
in the page to get the numbers: 23 ms for 2,500 pictures, 30 ms for
4,000, 62 ms for 10,000.

## Consequences

- The rows aren't equally tall: a row is between the target height and
  the limit (twice the target, or half the window), typically within a
  third of the target. Pictures alone in a row (a panorama in a
  narrow window, or the picture before one) are the visible
  exceptions.
- The layout depends on the dimensions in the metadata. Where they are
  missing or don't match what is shown (the preview embedded in a raw
  file can have other proportions, or not be turned), the item changes
  shape when its picture loads, moving the ones after it, as every
  picture did before.
- The grid needs browsers with `aspect-ratio` and the flex `gap`
  (all current ones, since 2021).
- A document grows with the page in its address: about 1.6 MB of HTML
  (before compression) at picture 2,500, and 32 MB at picture 50,000,
  which only a search of most of a large library reaches. If that
  matters, a document can start at a later page, with a link to the
  earlier ones. An address with a page past the end gets all the
  pictures of the search.
- Once the session has ended, a request for a further page fails (with
  401). The grid shows that loading failed, not that there are no more
  pictures, and asks for nothing more until it is loaded again.
- Without scripts, the link to the next page gives a document with
  all the pictures so far, from the top, not the next page alone.
- The frontend has two libraries less, and the image grid script
  shrank from 49 to 22 KB (15 to 8 KB compressed) then; the other pages
  carried `data-masonry` attributes that did nothing (Masonry was only
  loaded on the grid page), now removed.
- Pictures are requested lazily (`loading="lazy"`), and may be asked in
  a larger size than before, always one of the sizes built in advance
  (`autoimgsizes`).
