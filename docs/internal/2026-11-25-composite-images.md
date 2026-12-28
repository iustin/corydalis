# Composite images: links between images instead of shadow copies

Date: 2026-11-25 (specification agreed), implemented up to 2026-11-27.
Status: accepted, in PRs
[#104](https://github.com/iustin/corydalis/pull/104) (preparation),
[#106](https://github.com/iustin/corydalis/pull/106) (links) and
[#108](https://github.com/iustin/corydalis/pull/108) (browsing). Written
on 2026-11-28, from the specification, the commits and the pull
requests. The user-facing rules are in [Composite
images](../composite-images.md).

## Context

A range file is a picture whose name says it was made from a run of
frames: `d_01-03.jpg` is a panorama, HDR merge or stack of `d_01`,
`d_02` and `d_03`. The manual promised only a status rule: the frames'
raws are not "unprocessed", and the result is not "standalone".

The code implemented this by copying. Each range file created a "shadow"
per name of its range: a small image holding the range file as its JPEG,
merged later into the frame of that name. A result without a master took
its first frame's master. The values derived from a folder's images
(stats, time index, year, event) were computed before these steps, per
directory.

The rescan investigation (see [The memory and cost of a
rescan](2026-11-24-rescan-memory.md)) found two bugs here (stale folder
stats; shadows of one directory dropped when merging folders) and
planned patches for them. Instead, the behaviour was first written down
as a specification, with 14 cases (one folder each) run through the code
of the time by a scratch test:

- in 11 cases, the stored folder numbers and the numbers the folder page
  recomputed disagreed;
- in 11 cases, a size was counted more than once, or a frame was shown
  with another image's file (e.g. a range file of size 50 counted as
  200; all frames showing the panorama);
- a TIFF or a movie named like a range made frames "processed" and was
  viewed as if it were a JPEG; only the first frame could give a result
  its master; frames got the panorama's people and keywords; shadows
  stayed in memory and in the cache;
- with the sample regexes, `x_1-3` was a copy of `x_1`, not a range.

Most of these followed from the copies.

## Decision

A range is a link between images, and no file belongs to two images.
Terms: the result is a *composite image*, its frames are its
*components*; "range" is only the naming mechanism.

- **The link.** Once all directories of a folder are merged, one step
  (`finishFolder`) links the images by name: a composite image lists its
  existing components, each component the composite images covering it
  (`ImageRole`: `PlainImage`, `CompositeOf range components`,
  `ComponentOf composites`). Then it sets the statuses that depend on
  the link, fills the composite images' missing metadata, and computes
  the derived values once, from the final images.
- **Statuses.** The four statuses stay. A component with a master and no
  output counts as processed as soon as a composite image covers it,
  even one without an output yet; a composite image without a master is
  processed when any component has one.
- **Metadata.** A composite image takes the date, camera, lens and place
  of its first existing component when its own files lack them (each of
  the last three as a whole group), never the dimensions or orientation.
  Components get nothing from the composite image. (Since 2026-12-28 it
  takes more, see the follow-up below.)
- **Names.** A range is tried first on the whole name, and accepted when
  the last number isn't below the first, or for a wrapped camera counter
  (both numbers exactly four digits: `dsc_9998-0002`); otherwise the
  copy suffix is removed and the range tried again. A padded name with a
  shorter last number (`dsc_0001-2`) is a copy. The size limit (1024
  names) becomes the `maxrangesize` setting.
- **Movies** are never composite images or components, for now.
- **Browsing** (PR #108). A *hidden* component (covered, with no JPEG of
  its own) is left out of browsing, the viewer, search results, folder
  covers and the preview rendering after a scan; a search that finds one
  shows the composite images covering it. A search about the files
  themselves (by file name or problem, anywhere in the query) shows
  hidden components as they are. A component with its own JPEG stays
  visible. (Since 2026-12-28 a search no longer shows a composite image
  for a hidden component, see the follow-up below.)

## Alternatives

**Patching the shadows** (the fixes the rescan investigation had
planned: recompute the stats after the shadow steps, merge shadows in
folder merges, clear them afterwards). Rejected: it kept the copies,
from which most of the defects followed (double counted sizes, frames
viewed from the range file, the result taking one frame's dimensions).

**Making components count as processed only once the composite image has
an output.** Rejected: a composite image that exists (e.g. only its
TIFF) shows that the frames were used.

**A new visible status for covered components.** Rejected: the four
statuses are enough, with the link shown on the image pages.

**Only the first component giving a composite image its master.**
Rejected: which frame was kept on disk is an accident, not a different
kind of picture.

**Copy suffix first, then range** (the old order). Rejected: it made
`x_1-3` a copy. The cost of range first: a copy named like `x_1-3` in an
existing library becomes a range; padded camera names avoid the clash,
so such names are hand-made and rare.

**Giving components the composite image's people and keywords.**
Rejected: the tags describe the result, and a frame may not show what
the result shows. Searches find the composite image, whose page leads to
the components.

**Hiding components with their own output too.** Not done for now: an
output means its owner wanted it as a picture of its own. Both readings
have a case, so this may become a setting.

**Movies as composite images** (time-lapses, movies from clips). Left
out: the link is generic enough to add them later as a rule of their
own, but processed means something else for a movie.

**Out of scope:** components in other folders (for good: a link is a
name inside one folder), runs with gaps, several roots, nested composite
images, results named another way by the tool. All but the first could
later feed the same link from another source, such as a declared list of
components.

## Measurements

None beyond the 14 cases described in the context, run through the code
of the time (main before PR #104) by a scratch test that built each
folder from a list of files, merged its directories and applied the
shadow and range steps as a scan did.

## Consequences

- Folder numbers, the status page and the list page change for folders
  with range files (the changelog says so), and agree with the folder
  page.
- Components are viewed from their own files. The preview rendering
  after a scan skips hidden components; their previews are built from
  their raws when someone opens one.
- The repository cache's shape changed; old caches are rejected (see [A
  format version for the repository
  cache](2026-11-25-repository-cache-format-version.md)).
- A composite image counts once in the camera and lens statistics, with
  its own size, when it takes its camera from a component.
- Later ideas, not decided: show a composite image's exposure from its
  components (decided since, see the follow-up below); separate types
  for half-built and finished folders.

## Follow-up: a search looks at what browsing shows (2026-12-28)

### Context

A search for pictures tested every image alone, hidden components
included, and showed, for a hidden component that matched, the
composite images covering it. So the image shown was not the image
tested:

- A result could fail to match its search: `iso:100` showed a
  panorama without an ISO value, because a frame had it.
- A negation, or a search for a missing value, was true for a frame
  that lacks the value: `-person:Alice`, `no:person` and `no:rating`
  showed a panorama that is tagged and rated, because its frames are
  not.

A search that named a file name or a problem anywhere was about the
files (`atomIsAboutFiles`), and showed every file that matched.

### Decision

When a hidden component matches a search and its composite image
doesn't, three goals can't all hold: every result matches the search,
everything that matches is found, and hidden components stay out of
sight. Each way to treat that case gives up one of them. This design
gives up the second.

- **The search.** A search for pictures looks only at the images that
  browsing shows, and shows each one that matches as itself
  (`searchLooksAt`, used by `buildImageMap`, `searchFindsImages` and
  `folderCoverChoice`). A hidden component is neither tested nor
  shown, and no image stands for another. A search about the files
  looks at every image, as before.
- **What a composite image takes.** So that it is still found by what
  is on its components, it takes more from them when its folder is
  finished (`componentsExif`, `fillCompositeExif`): the people and
  keywords of all of them, added to its own, and, where it has none
  of its own, each exposure value that all of them have, with the
  same value (the ISO, the aperture, the focal length and its 35 mm
  equivalent, and the two forms of the shutter speed together). When
  one component lacks a value, that value is not shared. The date,
  camera, lens and place still come from the first component. The
  title, caption, rating, size, orientation and flash are never taken.
- **The image page** shows what the components give as one source,
  "Components", in the place of "First component".
- **Not changed:** the statistics, and so the searches shown as
  folders and the lists, count every image. `findsInLibrary`, which
  says whether an alternative of a search finds anything, counts
  every image too: it is asked without the rest of the search, which
  decides whether the search is about the files.

### Alternatives

**Showing the hidden component itself** when its composite image
doesn't match. Every result then matches and nothing is lost, but a
search for something missing, such as `no:rating`, lists the frames
of every panorama. Rejected as the default; it can come back as an
explicit word of the search language.

**Testing a composite image together with its hidden components.** A
positive term is true when any of them matches. A term for a missing
value is true only when all of them match. It was built as a
prototype. Rejected: terms joined by a space could then be true for
different frames, a shown image still didn't have to match, and each
field needed a decision on which of its terms count as negative.

**Only changing what a composite image takes**, and still showing a
composite image for a hidden component that matches. Rejected: it
makes the wrong results rarer, not impossible.

**Taking the first component's exposure values.** Rejected: a stack
of exposures would claim one shutter speed.

**Adding a component's rating, title or caption.** Rejected: they
describe or judge one image.

### Measurements

Times of `buildImageMap`, in ms, before (commit c6298e44) and after
this change, in an optimised build on a cloud machine with four
cores. A program generates each library, of 2,000 folders, and holds
it in memory. Each time is the mean of two rounds, and a round takes
the median of nine runs.

| Search | No composite images | 6,000 composite images | 12,000 composite images |
|---|---|---|---|
| all pictures | 245 → 241 | 293 → 250 | 196 → 127 |
| `-person:person71` | 276 → 263 | 359 → 294 | 254 → 159 |
| `no:person` | 104 → 98 | 130 → 104 | 96 → 47 |
| `iso:100` | 81 → 75 | 100 → 81 | 77 → 42 |
| `person=Person71` | 26 → 28 | 33 → 33 | 26 → 24 |
| `rating:5` | 22 → 27 | 27 → 27 | 26 → 18 |

The first library has 100,000 plain pictures. The second has these
and 6,000 composite images, each with five hidden components of its
own: 136,000 images. The third has 40,000 plain pictures and 12,000
such composite images: 112,000 images.

With composite images, a search is as fast or faster: a hidden
component is no longer tested, and its composite image is no longer
looked up and put in the results again. Without them, the last two
searches, for a rare value, are slower. Three more rounds on that
library confirmed it: the medians of the five rounds are 25.6 → 27.2
and 22.5 → 25.5. The other searches are equal within the noise of
the runs. The likely cause is the added check of each image; it was
not profiled.

### Consequences

- Every picture that a search shows matches it. A search that is not
  about the files and its negation show no picture in common.
  Together, the two show every picture that browsing shows.
  Properties over generated folders with composite images check
  this.
- What a composite image doesn't take from its components no longer
  finds it: an exposure value that not all of them share, a rating, a
  title or a caption of a component, or the date, camera, lens or
  place of a component other than the first. Such a component is
  reached from the page of the composite image or from the folder's
  image table. As before, no search for pictures lists a hidden
  component by its content.
- A word that only a hidden component has, in its title or caption,
  still counts as found in the library (`findsInLibrary`), so the
  search for it leads to a page of pictures, which is empty.
- A composite image counts in the lists for the people, keywords and
  exposure values that it takes, and can become its folder's cover by
  them.
- A panorama that crops a person out of a frame still names that
  person.
- The repository cache has a new revision, as the library's
  statistics change.
- Later, not decided: a word in the search language that shows every
  matching file, and search fields for the role, the shape and the
  aspect ratio of an image.
