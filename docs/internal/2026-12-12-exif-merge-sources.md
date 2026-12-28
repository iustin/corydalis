# Where an image's exif comes from

Date: 2026-12-12. Status: accepted.

## Context

An image is made of several files: a raw file, a sidecar, processed
files, movies. Each has its own exif, and the image's exif is merged
from them (`promoteFileExif`): most fields come from the first file
that has them, in a fixed order of the files, and a few (the people,
keywords and warnings) are combined from all files. A composite image
then fills in what it lacks from its first component
(`fillCompositeExif`). (Since 2026-12-28 it takes from all its
components, see the follow-up in [Composite
images](2026-11-25-composite-images.md).)

The files of an image often disagree, which is normal: a raw file
keeps what the camera wrote, while the sidecar and the processed files
get the later edits. But the merge kept nothing of which file each
field came from, so the image page could only show the merged exif
next to each file's, and leave the reader to work out which file won.
With several files that is hard, and it is the question the page is
there to answer.

## Decision

The merge tells where it takes each field from, and the repository
keeps none of it.

- `ExifField` names the fields of an exif, each field of the lens and
  of the flash on its own (the merge can take them from different
  files).
- `mergeFileExifs` takes the files in their slots (the raw file, the
  sidecar, the processed files, the master movie, the other movies),
  which it puts in the order of preference itself
  (`filePreferenceOrder`), with a function giving each file's exif,
  and a callback `note :: ExifField -> file -> m ()` in any monad. It
  calls the callback for each field it takes from a file: once for
  most fields, for each file that has any people, keywords (other than
  people) or warnings, and not at all for a field that no file has (or
  for the MIME type, which is never merged).
- `promoteFileExif`, which the scan and the cache loading use, calls
  it in `Identity` with a callback that does nothing, so the
  repository stores the same `Exif` as before.
- `fillCompositeExifWith` does the same for the fields a composite
  image takes from its component; `fillCompositeExif` is it with the
  callback that does nothing.
- A page that wants the sources merges the one image again, with a
  callback that collects the notes (e.g. in a `Writer`); the image
  page is to do so.

So the rule lives in one function: the page can't disagree with the
merge about which file a field came from, and a later change of the
merge rules changes both.

## Alternatives

- **Storing the sources in the repository**, e.g. a source next to
  each field of the image's exif: they would be kept for every image,
  in memory and in the cache, to serve one page about one image at a
  time; computing them again for that one image costs nothing worth
  keeping.
- **An exif record parameterised by a type constructor** (`ExifF f`,
  with `Identity` fields for the repository and fields carrying a
  source for the page): the types would say which exif has sources,
  but every use of an exif field would go through the wrapper (or a
  type family hiding it), and the derived instances (`Store`, `Data`,
  `NFData`) would get harder, all for one page.
- **A merge returning the exif and a list of the sources**, the
  repository keeping only the exif: as plain as the callback, but
  whether the scan pays for the list would depend on it staying an
  unevaluated thunk, which is easy to break unnoticed (the scan's
  memory use has been tuned with care, see [the memory and cost of a
  rescan](2026-11-24-rescan-memory.md)). With the callback, the scan
  builds no sources at all.
- **The page working out the sources itself**, by taking the files in
  the merge's order and finding the first that has each field's
  merged value: a second copy of the rules, which a later change to
  the merge could forget. A property test comparing the two would
  catch that, but one function needs no such guard.

## Measurements

A throwaway micro-benchmark (not in the repository) merged the exif
of 200,000 generated images of three files each (a raw file, a
sidecar and a processed file, with values drawn from a few per field),
seven runs per version: `promoteFileExif` as of commit `bfacd7b`,
copied into the benchmark, against this change's, both built with
`-O1` (non-dev), on a 4-core cloud VM. The fastest runs took
0.30-0.32 s with the old merge and 0.32-0.35 s with the new one, which
is about 0.1 µs more per image; the runs varied by up to twice that
with the garbage collection. For a scan that is about 10 ms per
hundred thousand images. The old and new merge also gave the same exif
for 20,000 cases from the tests' generator of exif (`genExif`).

## Consequences

- The image page can show, for each field, the file it came from,
  computed when the page is asked for.
- A change of the merge rules is made in `mergeFileExifs` (or
  `fillCompositeExifWith`), and must keep calling the callback for the
  fields it takes; the tests check the notes against the merged
  values.
- A new exif field needs an `ExifField` constructor, a call to the
  callback in the merge (and in `fillCompositeExifWith`, if a
  composite takes it from its component), and a case in the tests'
  `shownField`; a test fails until the constructor is added.

## Follow-up: the camera and lens of movies (2026-12-25)

Some cameras' movies have the camera's model without its serial number,
and the lens's specification without its name, so they counted as taken
by a second camera with a second lens. `Repository.Equipment` fills
these in from the images that have them:

- The folder's images of the model decide the camera if they are all
  from one body. A library can hold several bodies of one model, when it
  has the pictures of several photographers, and the folder tells them
  apart better than the library does.
- Otherwise the library decides, if one body took more than 95% of its
  images of the model (and is one of the folder's, if that has several).
  A library is mostly its owner's pictures, so the few from someone with
  the same camera would otherwise keep every movie of a folder without
  pictures from being filled in. Two bodies in regular use stay
  undecided.
- The lens is looked for first among those used on the movie's body, and
  only then among those used on others. Its serial number is taken only
  from the former, as each photographer has another copy of a lens; its
  name doesn't depend on whose copy it is.
- It needs the whole library, so it is a step after the folders are
  finished, both in a scan and when the repository is read from its
  cache (which merges the images' exif again).
- Only the image's exif is changed, never its files', and nothing in the
  repository marks the change. The image page, which merges the image's
  exif again from the files, takes the camera and the lens from the
  repository, and shows the fields where the two differ as inferred.
- Only movies are filled in. A picture without a serial number has
  usually lost it on purpose or in an export by someone else, so
  nothing says that it came from the library's camera.
