# Internal notes

Records of design decisions: why the code is the way it is, which
alternatives were considered and why they weren't chosen, and what was
measured to decide. The development notes say how to work with the
code as it is; these say how it got there.

Records are for designs: a data format, the structure of the code, or
an approach that later work has to follow (such as how strictness is
tested). A bug fix, test change or speed-up that sets no such rule is
explained by a code comment and its commit message, even when it was
measured and had alternatives; it gets no record of its own.

Each record is one file, named after the date of the decision and a
short name (`YYYY-MM-DD-short-name.md`), so that the files sort in
order and records written at the same time don't compete for a
number. A record stands on its own: it explains its context, so it
can be read without the discussion that led to it.

A record covers a topic, not a single change. A follow-up change on
the same topic (e.g. the second step of a plan the record describes,
or a small change the work led to) extends the record with a part of
its own, rather than starting a new one; the file keeps its name.
Once the work on a topic is done, its record isn't rewritten, except
to fix mistakes or to link to a newer record; a decision that is
revisited later gets a new record, which links to the old one.

A record has these parts:

- **Context**: the problem, and what the code did before.
- **Decision**: what was done.
- **Alternatives**: the other options, and why each wasn't chosen.
- **Measurements**: the numbers that informed the decision, with how
  they were measured (the code version, the data, the machine), so
  that they can be measured again.
- **Consequences**: what follows from the decision, for users and for
  development.

A record extended by a follow-up change has a part for each change,
each with these sections.

## Records

- 2025-09-26: [Executables that only build without the dev flag](2025-09-26-dev-flag-executables.md)
- 2026-11-24: [Strictness tests observe behaviour, not the heap](2026-11-24-behaviour-tests-not-heap-inspection.md)
- 2026-11-24: [The memory and cost of a rescan](2026-11-24-rescan-memory.md)
- 2026-11-24: [Static files bundled by esbuild and embedded in the binary](2026-11-24-static-files.md)
- 2026-11-24: [Pinning a fixed vector-hashtables](2026-11-24-vector-hashtables-pin.md)
  (extended on 2026-12-03 with the release and a fixed symbolize)
- 2026-11-25: [Composite images: links between images instead of shadow copies](2026-11-25-composite-images.md)
- 2026-11-25: [A format version for the repository cache](2026-11-25-repository-cache-format-version.md)
- 2026-11-25: [Splitting Pics into Repository modules](2026-11-25-repository-modules.md)
- 2026-11-25: [A generation number for the search cache](2026-11-25-search-cache-generation.md)
- 2026-11-27: [Sharing equal exif values per folder, and the exif redesign plan](2026-11-27-exif-sharing.md)
- 2026-11-27: [Restoring sharing after loading the repository cache](2026-11-27-restore-sharing-on-cache-load.md)
- 2026-11-27: [Coverage only for the code under test: hpc off per test module](2026-11-27-test-coverage-per-module.md)
- 2026-11-28: [A format version for the binary exif cache](2026-11-28-bexif-format-version.md)
- 2026-11-28: [Smaller time fields](2026-11-28-file-timestamps.md)
- 2026-11-28: [The image grid: rows laid out by the style sheet](2026-11-28-image-grid-rows.md)
- 2026-11-29: [The folders of a search: covers and a list](2026-11-29-folders-views.md)
  (extended on 2026-11-30 with the page of a folder, on 2026-12-01
  with its sub-folders by name, and on 2026-12-13 with the cover
  picture)
- 2026-11-29: [Folder events and hints](2026-11-29-inferred-folder-events.md)
- 2026-11-29: [Following a rescan without reloading pages](2026-11-29-live-rescan-status.md)
- 2026-11-29: [Messages to the user as toasts, not in the session cookie](2026-11-29-notices-not-in-session.md)
- 2026-12-01: [Paths quoted for a shell](2026-12-01-shell-quoted-paths.md)
- 2026-12-03: [One definition per search symbol](2026-12-03-search-symbol-definitions.md)
- 2026-12-04: [Container images built from signed release tags](2026-12-04-container-images.md)
- 2026-12-04: [Event kinds and categories](2026-12-04-event-kinds-and-categories.md)
  (extended on 2026-12-12 with the event atom by name only)
- 2026-12-06: [Cache file names, the cache lock, and renaming the cache](2026-12-06-cache-file-names.md)
- 2026-12-06: [Thumbnails for the lists of pictures](2026-12-06-table-thumbnails.md)
- 2026-12-06: [Preview sizes: a srcset everywhere, no browsing size](2026-12-06-preview-sizes.md)
- 2026-12-09: [Previous and next in a search](2026-12-09-search-steps.md)
  (extended on 2026-12-12 with a value tried in its own folders and
  with stepping by event, and on 2026-12-13 with the folder and image
  pages, and the viewer, within a search)
- 2026-12-12: [The canonical form of a search](2026-12-12-canonical-search-form.md)
- 2026-12-12: [A date for every folder](2026-12-12-folder-dates.md)
  (extended on 2026-12-13 with the year of the last picture)
- 2026-12-12: [Where an image's exif comes from](2026-12-12-exif-merge-sources.md)
- 2026-12-13: [The folders by day](2026-12-13-folders-by-day.md)
- 2026-12-15: [Exposure settings as steps of their scales](2026-12-15-exposure-steps.md)
- 2026-12-15: [Megapixels in tenths, listed by sensor generation](2026-12-15-megapixel-tenths.md)
- 2026-12-15: [Focal lengths in the 35 mm equivalent](2026-12-15-equivalent-focal-length.md)
- 2026-12-17: [Folders or pictures: what a search is shown as](2026-12-17-folders-or-pictures.md)
  (extended on 2026-12-17 with the alternatives that find nothing,
  and on 2026-12-19 with the library's statistics, the search that
  runs and the index of values)
- 2026-12-17: [A search language written as text](2026-12-17-search-language.md)
  (extended on 2026-12-17 and 2026-12-18 with a part for each step
  of building it, on 2026-12-23 with the date field and with the
  days of every year, and on 2026-12-29 with the technical fields
  and with the shape, the aspect ratio and the role of an image)
- 2026-12-21: [Suggestions for a search that is being typed](2026-12-21-search-completion.md)
- 2026-12-25: [Downloading the flagged images](2026-12-25-picture-download.md)

The records dated before 2026-11-28 were written on that day, after
the fact, from the pull requests, commit messages and investigation
notes of the time; each says so.
