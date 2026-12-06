# Thumbnails for the lists of pictures

Date: 2026-12-06. Status: accepted.

## Context

Three pages list pictures in a table, each with a small picture per
row: the technical image list (a search's pictures), a folder's List
tab, and the folders list's List view (a cover per folder). All three
show them in boxes of about 64 CSS pixels.

Only the technical image list used the thumbnails (the previews up to
the `thumbnailsize` setting, 64 by default): PNG images, padded to a
square with transparency, drawn at the setting's size in CSS pixels.
The padding gave that list its square, but made the thumbnails useless
for the other two, which crop or fit their pictures to a box of their
own: they used previews of the browsing size (1,024 by default)
instead ([The folders of a search: covers and a
list](2026-11-29-folders-views.md)), sixteen times the side for a box
of 64 × 48. On a screen of
twice the density, the 64 pixel thumbnails were soft too.

## Decision

- Thumbnails are JPEG images, keeping their picture's shape, no longer
  padded. PNG was only needed for the transparency of the padding.
  They are built by `-thumbnail` as before (sampled down cheaply
  first, metadata profiles dropped, colour profile kept, turned
  upright by `-auto-orient`), at a fixed quality of 92: without one,
  convert takes a JPEG picture's own estimated quality, as for the
  scaled previews. All previews are now JPEG images, so the kind of a
  preview (`PreviewFormat`) only decides how it is built and named;
  its MIME type, coder and checked signature are the same.
- The lists' boxes come from the style sheet, not the setting, which
  only chooses the file:
  - the technical image list and a folder's List tab: a square of 64,
    the picture whole in it (`object-fit: contain`): in a list of
    pictures, the shape is one of the ways to recognise one, and a
    square fits landscapes and portraits alike (a portrait gets 43
    pixels of width, against 32 in a box of 64 × 48);
  - the folders list's List view: 64 × 48, the cover cropped (`cover`),
    as a cover only stands for its folder.
- The sample configurations set `thumbnailsize` to 192 (the test one
  too). On a screen of twice the density, a box of 64 is 128 device
  pixels; a 3:2 picture cropped to 64 × 48 needs a longest side of
  about 144. 192 covers both.
- `thumbnailsize` is required, so existing configurations keep their
  value, and the lists use it as it is. A size below 192 is a
  configuration warning (`smallThumbnailWarning`), which the server
  logs at start-up and the status page and the navigation bar's
  status icon show.
- The thumbnails are named `.thumbN.jpg` (see [Cache file
  names](2026-12-06-cache-file-names.md)), so the PNG ones are no
  longer in use: the cache cleanup deletes them, and the thumbnails
  are built again (`db-util rename-cache` names old ones `.thumbN.png`,
  by the format they have, taking the sizes up to the configured
  `thumbnailsize` for thumbnails: so it runs before that setting is
  raised, as the upgrade notes say).
- The ImageMagick policy allows writing JPEG images only, the format of
  all the previews; PNG is still read.
- A picture's transparent areas lose their transparency in its
  thumbnail, as in its scaled previews (black when it is scaled down,
  otherwise the colour stored under them): a known limitation in the
  user manual, not fixed (`-background <colour> -alpha remove` would,
  at no cost for other pictures, but needs a colour that suits both
  themes).

## Alternatives

- **Thumbnails of 256.** They only help screens of three times the
  density, phones, where these lists are hardly used, for about 60%
  more bytes than 192 (1.4–1.75 times, picture by picture).
- **PNG thumbnails without padding.** About three times the size of
  JPEG ones for photographs, with no visible difference.
- **A new size between the thumbnails and the browsing size (e.g.
  512) for the lists.** One more preview of every picture in the
  cache, while the padded thumbnails stayed of use to one list only.
- **The display size following the setting**, as the technical image
  list did. With 192 pixel thumbnails, its column would be 192 pixels
  wide; the style sheet sets the same box as the other lists instead.

## Measurements

On six sample photographs (the test pictures of scikit-image), bytes
per picture: today's padded 64 pixel PNG thumbnails, 3.5–10.8 KB; JPEG
at 192 and quality 92, 9.0–21.2 KB; JPEG at 256, 17.9–37.3 KB; PNG at
256 without padding, 55–113 KB. Shown at three times their size, the
PNG and JPEG thumbnails can't be told apart (PSNR 36–38 dB).

Those pictures were PNG files, whose thumbnails get the colours at
full resolution (ImageMagick halves them below quality 90). A JPEG
picture's thumbnail keeps the picture's own colour sampling instead
(e.g. halved, for most camera JPEG files), so it is smaller still.

The orientation and metadata checks (a JPEG with orientation 6 and a
TIFF with orientation RightTop both give an upright thumbnail with no
orientation; no EXIF, XMP, IPTC or comment) were made with
ImageMagick 6.9.12 and 7.1.1 (Debian 13), with the same results, as
were the quality, the colour sampling, the shape and the black of
transparent areas; the tests check them with the ImageMagick of the
test system.

## Consequences

- After upgrading, all thumbnails are built again, once.
- The folders list's List view and a folder's List tab download
  thumbnails, not browsing size previews; a folder's List tab's rows
  grow from 48 to 64 pixels.
- With an old configuration (`thumbnailsize: 64`), the lists show 64
  pixel thumbnails, soft on high-density screens, until the setting is
  changed; the configuration warning says so.
