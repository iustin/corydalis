# Folder events and hints

Date: 2026-11-29 (first two parts), 2026-11-30 (third part, and its
copyable path). Status: accepted, in
[PR #123](https://github.com/iustin/corydalis/pull/123) (generic
events from the number of pictures),
[PR #130](https://github.com/iustin/corydalis/pull/130) (hints
instead of inferred events) and
[PR #134](https://github.com/iustin/corydalis/pull/134) (the folder
events page) and
[PR #136](https://github.com/iustin/corydalis/pull/136) (copying its
path).

Folders can declare an event in their `corydalis.yaml`; the others
used to get an inferred one, from rules over their pictures. The
first part added a rule; the second stopped storing what the rules
infer, keeping it as a hint next to what the folders declare; the
third added the pages to review the hints and write the files.

## Generic events from the number of pictures

### Context

A folder can declare an event in its `corydalis.yaml` (a name, a kind:
generic, birthday, getaway, grand vacation or work trip, and people).
A folder without one got an inferred event only from the dates of its
pictures: a getaway if they span more than two days, a grand vacation
from a week (`implicitEventFromDateRange` in `Repository.Build`).

Events tell the folders that matter from the rest. A collection can
have a few hundred folders in a year, most of them a few pictures of
an ordinary day, with the occasions among them. A list of a year's
folders is unusable at that size unless the everyday ones can be
folded away, which the
[redesign of the folders list](2026-11-29-folders-views.md) does: folders with an event get a cover each, the others are grouped
by month.

That only works if the events are known, and declaring them is work
that takes time for a collection of any size. Until it is done, the
only events are the inferred ones, and those missed every occasion of
one or two days: a birthday, a hike, a party.

### Decision

A folder with at least 52 pictures gets an inferred generic event,
unless it has an event already: a declared one always wins, and the
one inferred from the dates comes before the one from the count, as
it says more about the kind (`implicitEvent`, `implicitEventFromPicCount`
and `implicitEventMinPics` in `Repository.Build`).

- The count is the number of the folder's pictures as the folder
  lists show it (the size of its image map): movies count, and so do
  the components of a composite image (the frames of a panorama, which
  browsing hides unless they have a processed file of their own) and
  sidecar files left without a picture. So "at least 52" can be
  checked against the number the user sees. Since the dates come
  first, the count only decides for pictures of a short span (at most
  two days from the first to the last), or without dates.
- The event says how it was inferred (`implicitPicCountDesc`, next to
  `implicitDateRangeDesc`), which the folder page shows.
- 52 is a guess: a number between "a few pictures of an ordinary day"
  and "an afternoon with a camera", a little above the round 50. It is
  a constant, not a setting.

The repository cache's revision is raised (`CacheRevision2`), so that
the first start after the upgrade scans again. Loading a cache does
compute each folder's event again (finishing the folder again is how
the sharing between its values is restored, see [Restoring sharing
after loading the repository
cache](2026-11-27-restore-sharing-on-cache-load.md)), but the
repository's own values are loaded as they are, among them the
folders counted per kind of event (from which the home page takes the
kinds it lists, and the list of event kinds its counts), and would no
longer match the folders.

### Alternatives

**Declaring events by hand only.** That is the precise way, and stays
the one that wins. But it needs work on hundreds of past folders
before the folders list becomes usable. A page listing the inferred
events, with the text to put in a folder's `corydalis.yaml` to
declare one, is planned separately to make that work easy.

**The camera as the sign** (most pictures taken with a camera that
isn't a phone). A camera is often what is taken to an occasion, but
this needs a notion of "phone" (a list of models, or a setting), and
fails for people who only use a phone. Not tried; it could be added
as another rule.

**A setting for the number.** Not until real use shows that one
number doesn't fit: a setting is a thing to document and to test, and
the declared events already allow overruling the guess for a folder
that should be an event. What can't be expressed yet is the opposite
(a folder of 60 everyday pictures that is not an event); see below.

**Counting only the pictures that browsing shows** (without the
components of composite images). Closer to "how much there is to
see", but then the limit doesn't match the count shown in the lists,
and a folder with one long panorama is rare enough not to matter.

**Keeping the old caches, and computing the repository's values again
on load**, from the folders, as a scan does. It would avoid one scan
per change of the rules, at the cost of that work at every start, and
of a cache holding values that are never used. The record of the
cache's format version already preferred rejecting old caches to
fixing their values on load.

### Measurements

None. No library with real folders was at hand to count how many
folders of a year reach 52 pictures. If that turns out to be most of
a year's folders, the number is wrong for that collection, and the
alternatives above (a setting, the camera) are the next step.

### Consequences

- Searches by event kind and by event name, and the home page's event
  kinds, now find the folders with many pictures, as generic events
  named after the folder.
- A folder can't be declared not to be an event: one with 60 everyday
  pictures is an inferred event. This is tied to an open question,
  whether "event" should become the folder's kind, with "everyday" as
  one of the kinds that a `corydalis.yaml` can declare.
- The first start after the upgrade scans again.
- A later change to these rules needs a new cache revision too (see
  the development notes, "The repository cache's format version").

## Hints instead of inferred events

### Context

After the first part, a folder without a `corydalis.yaml` got an
inferred event from three rules (more than two days, a week or more,
at least 52 pictures), stored in the folder like a declared one
(`Maybe Event`, the event saying where it came from). The rules can
only guess: a busy ordinary day has many pictures, a one-day occasion
can have few. Yet the guesses were treated as facts: the event
searches found them, the home page counted them, and a folder could
not be declared *not* to be an event (see the first part's
consequences).

The event type also repeated itself: a constructor per kind, each
with the same name, people and source fields.

The rules exist to highlight folders before anyone has declared
anything, so that a list of a year's folders can show the occasions
and fold the rest; declaring events by hand is the way to get them
right, and is meant to be done for every folder that matters, with a
page listing the folders to review (planned separately).

### Decision

Only what a folder's `corydalis.yaml` says is stored; what the rules
make of a folder is a hint, computed when needed.

- `Event` is one record: a kind (`EventKind`: generic, birthday,
  getaway, grand vacation, work trip), a name and people. It no longer
  says where it came from, as it only ever comes from a file.
- A folder keeps its `EventCuration`: `Unreviewed` (no usable file),
  `DayToDay path` (the file says the folder is no event) or
  `Tagged path event`, with the file's full path in both.
- `EventHint` (`SeveralDays`, `AWeekOrMore`, `ManyPictures`) is what
  the rules say, by `folderHint`, from the folder's date range and
  number of pictures; `hintKind` maps it to the kind it suggests.
  `folderHighlighted` says whether to show a folder as an event: it
  declares one, or it declares nothing and has a hint.
- A `corydalis.yaml` can say `kind: day-to-day`, and an event's name
  is optional (the folder's name then).
- A folder should have one `corydalis.yaml`. If its directories in
  several trees have one each, the scan reports an error naming the
  files (`eventFileConflicts`), and the folder keeps the one in a
  source directory, or any of them if several are
  (`pickCuration`). Before, the file of the directory merged last
  won, silently.
- The event searches and the counts per kind only see declared
  events; there is no search for hints (the listing page will show
  them).

### Alternatives

**Keeping the inferred events, with a day-to-day kind added.** A kind
field holding `DayToDay` next to the event kinds, and a source saying
inferred or declared. Every combination then needs a meaning (an
inferred birthday? a declared day-to-day with people?), and the
inferred value still poses as data.

**Inferred and declared as two constructors** (`Inferred rule |
Tagged event`), the rule giving the kind. Symmetric and free in memory
(a constant constructor per rule), but still stored, so a change of
the rules needs a cache revision, and the searches would have to
choose between the two. Keeping the rules out of the data removes
both questions.

**A search for the hinted folders.** The search language is already
large, and the listing page is the place to review hints.

**A smarter rule** (e.g. a home location, telling outings from
holidays). Any rule fails for some collections; with hints only used
until folders are declared, a simple rule is enough.

### Measurements

None: the memory cost is by construction. `Unreviewed` is a
constructor without fields, shared by all folders without a file,
like the `Nothing` it replaces; a hint isn't stored at all. A
declared event costs a little less than before: a `Tagged` cell, the
record and the path as a `ShortText`, instead of a `Just`, the record,
an `EventExplicit` and a `Just` around the path as a `String`. A
day-to-day folder costs a `DayToDay` cell and the path.

### Consequences

- Event searches, and the home page's event kinds, find nothing until
  folders declare events; folders that only look like events are
  found by neither.
- The folder page shows the declared event or day-to-day, with the
  file saying so, or, without a file, what the folder looks like and
  why.
- The hint rules can change without a cache revision, as nothing they
  compute is stored. The cache's format changes once (the shape of
  `PicDir`), so the first start after the upgrade scans again.
- `folderHighlighted` is for the folders list's redesign, which will
  give the highlighted folders a cover each.

## The folder events page

### Context

After the second part, a folder's event is only what its
`corydalis.yaml` says, and declaring one means writing that file by
hand: knowing the keys, the kind keywords, the YAML quoting of a name
with a colon or a quote, and which of the folder's directories to put
it in. The hints say which folders are worth it, but were only shown
one folder page at a time.

### Decision

- `/curate/events` lists, by year (oldest first, folders without a
  date last), the folders that declare nothing but have a hint
  (Suggested), with the hint's reason, and the folders with a file
  (Declared: events and day-to-day folders together, with the file).
  The Curate page counts both, and a folder's page links to its event
  page.
- `/curate/events/<folder>` shows the folder's `corydalis.yaml`, ready
  to copy, and where to save it. It starts from the folder's file, or
  else from its hint (a generic event without one), named after the
  folder without the date it starts with (`nameFromFolder`), with the
  people tagged in its pictures, most frequent first. The kind (the
  five kinds and day-to-day), the name and the people are editable,
  and the file follows them as they change.
- The file always says the `kind`, leaves out the `name` when it is
  the folder's (the default), and the `people` when there are none; a
  day-to-day file is only its kind.
- Corydalis never writes the file. The page shows the target path:
  the existing file, else a file the last scan ignored (as it is
  `Unreviewed`, like a folder without a file), else the folder's
  directory in a source tree (whose file wins, see the second part),
  else its main directory. It lists the files the scan ignored, with
  why, and the ones not used as another is, and warns of a folder with
  more than one file, used or not.
- Each folder keeps what is wrong with its `corydalis.yaml` files
  (`pdEventErrors`, in the cache too): the files the scan ignored
  (`EventFileIgnored`, with why) and the files it doesn't use as
  another of the folder's directories has one (`EventFileUnused`, see
  `pickCuration`). Most folders have none, and an empty list is a
  pointer to the one shared empty list. The status page's error for a
  folder with more than one file is made from these, once the
  folder's directories are merged.
- The server is the only writer of the file. It turns the fields
  into what the file is to declare (`draftDecl`, giving the
  `EventDecl` that the file's reader gives), and writes that with
  YAML's encoder (a `ToYAML` for `EventDecl`, the inverse of its
  `FromYAML`; the kinds written plain, as the manual spells them). A
  property test parses what it writes back with the same reader,
  checking that it gives the fields' declaration.
- The page shows the file for the folder's starting fields, so it
  can be copied by hand without the script. As a field changes, the
  page's script (`js/event-draft.ts`) gets the file for the fields
  from a read-only endpoint (`/curate/events/<folder>/yaml`, the
  fields as query parameters, the file as JSON), once they stop
  changing for a moment; until it has it, the file shown is dimmed,
  and Copy waits for it (or refuses, if getting it failed). The form
  doesn't let the browser restore the fields of an earlier visit, so
  the file shown is always the one of the fields.

- The pages always require logging in, also on public sites: they
  are for whoever writes the files, and show where the files are.

### Alternatives

**Saving the file from the page.** One click instead of copying, but
the server would need write access to the picture trees (it needs
none today), a form with its own protection against cross-site
requests, and a way to report a file the next scan rejects. Copying
keeps all writes with whoever owns the trees.

**Writing the file in the script too**, so that edits need no
request. Either a second, hand-written writer (the YAML quoting of a
name, twice, kept in step by shared test cases, and the two still
able to quote differently), or a YAML library in the script (a
dependency for three keys). A request after the fields stop changing
costs little on a page that is about one folder.

**A hand-written writer on the server.** Full control of the layout
and quoting, but a second implementation of YAML's quoting rather
than the inverse of the reader.

**A third tab for day-to-day folders.** They are declared too, and
few; the Declared tab shows them with their kind.

**Finding the ignored files in the scan's errors**, which already
name them (and a folder with more than one file). Nothing new to
store, but it parses text written for the status page, and only
knows about the last scan, not a repository loaded from the cache.

**An `Ignored path reason` curation** next to `Unreviewed`. It can't
say that a folder uses one file and ignores another, which is
possible as a folder can have a directory in several trees.

### Measurements

None: the pages compute the hints of all folders on each request,
from data the folders already have, and store nothing new.

### Consequences

- Declaring an event is: open the folder's event page, adjust,
  copy, save the file where shown, rescan.
- The file has one writer: a new key needs the `ToYAML` (and the
  page's fields), not a second writer.
- Editing the fields needs the server; without it, the page keeps
  the last file it got, dimmed, and says why.
- Removing or replacing a folder's file is still done by hand.

### Copying the path (2026-11-30)

The target path was plain text in its sentence ("Save as 'PATH':"),
so a triple click selected the whole line, and copying it meant
dragging over it. Now:

- A button after the path copies it, as shown: quotes included, as
  `quoteMarkup` writes it for pasting in a shell. It shares the
  copying, and its fallbacks (selecting the text to copy by hand), with
  the file's Copy button.
- A triple click selects just the path, quotes included. The line is
  a flex row that can't be selected, apart from the path (a
  `.user-select-text` class, with the `-webkit-` prefix that Safari
  needs; Bootstrap's `user-select-auto` would follow the line's
  `none`). Both are needed: the production templates put newlines
  between the tags, and in Chromium a triple click on an unselectable
  line still adds its end (two newlines), and on a selectable flex row
  too; without the flex row, the space after the path is selected.
  Checked in Chromium only (the e2e test compares the selection with
  the path).

Alternatives: selecting the path from a script on a triple click
(works whatever the markup, but overrides the browser's own
selection), and the path on a line of its own (a triple click there
still adds the line's end).

The quotes are not escaped: a path with a `'` is shown, and copied,
as a string a shell can't read. That was already so for the text, and
such folder names are rare. (Since then, the quotes are escaped: see
[Paths quoted for a shell](2026-12-01-shell-quoted-paths.md).)
