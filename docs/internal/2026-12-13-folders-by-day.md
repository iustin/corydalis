# The folders by day

Date: 2026-12-13. Status: accepted.

## Context

Since [A date for every folder](2026-12-12-folder-dates.md), every
folder has a day, and the pages that list folders order them by day,
then by name. That order was written out in each of them: the
folders' views sort the folders of a search by day (keeping the order
of their names within a day), and the events page sorts the folders of
a year by day and name. The repository kept the folders only by name,
so these pages got them by name, and sorted them.

A folder's page that is to step to the previous and the next folder,
in that order, needs more: the neighbours of one folder among all of
them, on every page load. Without the folders in that order, it has to
go through all of them each time.

## Decision

The repository holds its folders twice: by name, as before
(`repoDirs`), and by day then name (`repoDirsByDay`, a
`Map (Day, ShortText) PicDir`). The key of a folder in the second map
is `folderDayKey`: its day (`pdDate`) and its name. The order of the
folders by day is defined there, once.

Both maps hold the same folder values; the second one adds only its
own keys and structure.

- **One function sets both.** `setRepoDirs` sets the folders by name
  and builds the folders by day from them. The constructor of
  `Repository` and the fields of the folders are not exported, so a
  record update of the folders doesn't compile outside the module,
  and the two maps can't disagree. (The folders by name must be keyed
  by their names, as they always were: the folders by day use the
  names too.)
- **The field is strict**, like every other field of the repository:
  the map is built as soon as the repository is evaluated, and forcing
  the repository (as the scan does, before publishing it) forces the
  map's keys. The values are those of the folders by name, so `rnf`
  only walks the keys, with a fold, without building a list of them.
- **The cache holds a stored form of the repository.**
  `StoredRepository` is a record of what is written: the folders by
  name, the statistics, the exif, the status and the serial, with the
  `Store` instance that the compiler derives. `Repository` has no
  `Store` instance. `toStored` gives the stored form of a repository,
  and `fromStored` builds a repository from it, with its folders by day.
  `fromStored` names every field of `Repository`, so a new field doesn't
  compile until it says where its value comes from. Loading the cache
  first shares the folders' values again (see [Restoring sharing after
  loading the repository
  cache](2026-11-27-restore-sharing-on-cache-load.md)), and only then
  calls `fromStored`, so the map is built once, from the folders the
  repository keeps.

The repository is encoded as before: the same five values, in the same
order. Only the format's hash at the start of the cache changed, once,
when the cache's type started to name `StoredRepository`. The folders by
day are not part of the cached shape, so a change to `folderDayKey`
needs no new `CacheRevision`.

## Measurements

Synthetic folders of 10 pictures each, built in memory, over about
2,100 days (so that many days hold several folders), dated by their
pictures; the real `setRepoDirs` of this change, in an optimised build
without the `dev` flag, on a 4-core VM, with a benchmark program
replacing the scanner's `main` (a local tool, not in the repository).
Times are the median of 5 runs; the ranges are those of three such
runs. "Forcing the repository" is `setRepoDirs` on an empty repository
and `force` of the result: building the map, and walking all the
folders, as the scan does before publishing a repository. The heap is
GHC's live bytes after a major collection, with and without the map.

| Folders | Building the map | Forcing the repository (for scale) | Heap of the map |
|---------|------------------|------------------------------------|-----------------|
| 1,000   | 0.2 ms           | 2-4 ms                             | 0.09 MB         |
| 5,000   | 3-7 ms           | 20-27 ms                           | 0.44 MB         |
| 20,000  | 22-31 ms         | 93-168 ms                          | 1.76 MB         |
| 50,000  | 91-149 ms        | 270-372 ms                         | 4.40 MB         |

The map costs 88 bytes per folder. Forcing its keys as well, as `rnf`
does, cost no more than building the map, within the noise of these
runs. Of the forcing of the whole repository, which a scan and a load
do anyway, the map is a twentieth at 1,000 folders, and from a tenth
to a half at 5,000 to 50,000.

## Alternatives

- **Storing the map in the cache.** The file would hold every folder
  twice, or a second structure to rebuild the sharing from, for a map
  that takes milliseconds to build.
- **A `Store` instance of `Repository` written by hand**, which leaves
  the map out. It is an encoding the compiler doesn't check against
  the type: a new field could be forgotten, or written in the wrong
  order.
- **A lazy field for the map**, built on first use. It would be the
  one lazy field among strict ones; it would only save building a map
  on a load that is then thrown away, which the stored form already
  avoids.
- **A tuple as the stored form.** Its five values would have no
  names.
- **A plain second field kept in step by hand.** Every place that sets
  the folders would have to remember the other map.
- **A key with the time of day.** Folders have a day, not a time,
  since [A date for every folder](2026-12-12-folder-dates.md).
- **Sorting on every page load**, as before. It costs time on each
  load, and finding a folder's neighbours still goes through all the
  folders.

## Consequences

- Every place that sets the folders goes through `setRepoDirs`, the
  tests included.
- Setting the folders costs the building of the second map: once per
  scan, and once per start from the cache.
- A page can list the folders a search finds in their order by
  filtering the folders by day. The folders' views still sort what
  they show, as they group it, so that they stay right for any input;
  on folders already in order, that sort is one pass. The events page
  takes its folders by name and sorts those of each year by
  `folderDayKey`: the order is the same, but there the sort does real
  work, on the folders of each year.
- A folder's neighbours among all the folders are a lookup away; among
  those that a search finds, the map is walked outwards from the
  folder until one is found on each side.
