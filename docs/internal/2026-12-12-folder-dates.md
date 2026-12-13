# A date for every folder

Date: 2026-12-12. Status: accepted. Extended on 2026-12-13 with [the
year of the last picture](#the-year-of-the-last-picture-2026-12-13).

## Context

A folder's date was the earliest exif date among its pictures
(`finishFolder` in `Repository.Build`), and its year the year of that
date. A folder without a dated picture had neither: one with only
undated pictures (scans, for example), one with only untracked files,
or an empty one.

The missing date was handled in about ten places, each in its own
way: the folders' views put such folders last, in a group without a
date ("No date", at `#undated`; see [The folders of a search: covers
and a list](2026-11-29-folders-views.md)); the events page put them
under an unknown year; the steps from one event to the next put the
events without a dated folder last (see [Previous and next in a
search](2026-12-09-search-steps.md)); the viewer showed their year as
"?"; the breadcrumb and the search by year had cases of their own; the
folder's page and the events page showed no dates for them. Ordering
all the folders in one way, by date then by name, which pages that
step from a folder to the next would need, needed one more such case.

Yet a folder's name usually holds its date: the default `dirregex`
setting, `([0-9]{4}-[0-9]{2}-[0-9]{2})(.*)`, is not anchored, so the
default asks every folder's name to hold ten characters shaped like a
date, somewhere. The name's date was only read for display (to drop a
leading date from the name shown next to the folder's dates).

## Decision

Every folder has a date, a day without a time (`pdDate :: Day`). The
first of these sources that gives one wins:

| Order | Source        | The date                                         | A scan error |
|-------|---------------|--------------------------------------------------|--------------|
| 1     | Its pictures  | The day of the earliest exif date among them     | No           |
| 2     | Its name      | The first real `YYYY-MM-DD` in it                | No           |
| 3     | Its files     | The day of the earliest modification or change time among all its files, in UTC | Yes |
| 4     | Nothing       | 1970-01-01, for a folder without files           | Yes          |

"The first real date in the name" (`nameDate`): each position of the
name is tried from the left; the ten characters there must be four
digits, a dash, two digits, a dash and two digits, and name a day that
exists; and there must be no digit right before or after them, as they
are then part of a longer number. So `2024-02-30 trip 2024-03-02`
gives 2024-03-02, `2024-05-04-06 trip` gives 2024-05-04, and
`12024-05-04` and `2024-05-045` give nothing. A year alone, or a year
and a month, doesn't count.

The files of a folder are the files of all its images and its
untracked files; a `corydalis.yaml` is one of these, so a folder that
holds nothing else is dated by its times.

The earliest date of the pictures is read from the folder's
statistics (the start of `sDateRange`), which `finishFolder` computes
from the same pictures, so there is no second pass over them.

A date guessed from the times of the files (or the fixed date of a
folder without files) is a **scan error**: the scan lists each such
folder (`guessedDates`), with the day it got, among the errors of the
scan (at `/status/errors`, and counted in the navigation bar), until
the folder gets a dated picture or a date in its name. A date from the
name is no error: the name is chosen, while the files' times only say
when the files were copied.

The source of a date is not stored in the folder: no page shows it,
and the scan computes it again when it lists the guessed dates
(`finishedDate`). The year (`pdYear`) stays a stored field, as the
searches read it for every folder.

The fixed date of a folder without files (`epochDate`, the day that
the times of files count from) is also the date of a folder that isn't
finished yet.

The date is a day, not a time, because nothing but an order within a
day read the time, and that order was not a sound one: a folder dated
by its name would have been at midnight, so before every folder of the
same day dated by its pictures, whatever their names. With days, the
folders of a day, and the events that start on it, are in the order of
their names everywhere, as in the folders by day that come next.

## Alternatives

- **Keeping the missing date**, with its cases in every page. It made
  one order for all the folders a case more, and the cases weren't
  handled alike.
- **A date key in `corydalis.yaml`.** The file is about events; a file
  holding only a date would declare an event, and the name already
  holds the date in most libraries.
- **The files' times as a real date**, without an error. They say
  when the files were copied or touched, which for scans and copied
  folders may be years after the pictures.
- **The directory's own times for a folder without files.** The scan
  keeps only the names of the directories, so this would carry more
  data through it for a rare case; a fixed, visibly wrong day reported
  as an error is enough.
- **A year alone in a name** (`1987 scans`). It only matters for a
  site whose own `dirregex` allows such names, and a year is no day:
  the folder would need a day within it chosen somehow.
- **Keeping the time of the earliest picture** (a `LocalTime`), with
  midnight for a date from the name or for 1970-01-01. It only ordered
  the folders and events of a day, and not soundly (see above).
- **The server's time zone for a guessed date.** The date is computed
  in pure code, during the scan, and is a guess in any case; UTC keeps
  it the same wherever the server runs.

## Consequences

- A folder dated by its name or by a guess is found by a search for
  its year, and its year is among the years of the home page.
- The search for folders without a year (`no-year`) finds only the
  folders that hold a picture without a date; it no longer finds the
  folders without any date. Pictures can still lack a date.
- With the default `dirregex`, nearly every folder whose pictures have
  no date gets it from its name. A guess needs a name whose ten
  characters are no real date or part of a longer number
  (`12024-05-04`), or a site with its own pattern.
- Each folder with a guessed date is one scan error, until the folder
  gets a dated picture or a date in its name.
- The code can treat a folder's date and year as always present, and
  the cases of the missing date go away from the pages.
- Every event has a start, that of its earliest folder, so the steps
  from one event to the next no longer put the events without a dated
  folder last.
- The folders' views have no group without a date: its heading ("No
  date"), its entry in "Jump to", its address (`#undated`), and its
  rows with an empty `data-month` are gone.
- Where the pages show the days of a folder's pictures (the folder's
  page, the views of the folders, the events page), a folder without
  dated pictures shows its own day (`folderDaySpan`), so a folder dated
  by its name is shown like one dated by its pictures; the views of the
  folders also drop the date at the start of its name. The details of
  a folder still say that its pictures have no date.
- The scan errors of a cache from before this change lack the guessed
  dates, so the cache revision changed (`CacheRevision3`).

## The year of the last picture (2026-12-13)

Each folder also keeps the year of its latest dated picture, so that a
search by year reads at most two years of a folder rather than all its
days.

### Context

A search by year finds a folder by its own year (`pdYear`), or by the
year of one of its pictures. The second test went through the days
of the folder's pictures (`gExifDays`), for every folder that the
first didn't find: a search for one year read all the days of nearly
every folder of the library. Searches for folders are not cached, so
the folders' views and the previous and next buttons of a folder's
page (see [the folder page within a
search](2026-12-09-search-steps.md#the-folder-page-within-a-search-2026-12-13))
ask the search about the folders on every load; searches for pictures
that are not in the search cache ask it too, to skip the folders that
can't have any (`folderMayMatch`).

### Decision

**A folder keeps the year of its latest dated picture** (`pdEndYear`),
beside its year, which is that of its earliest one. Without dated
pictures it is the folder's year (`pdYear`). `finishFolder` sets it
with the other values derived from the pictures, from the end of
`folderDaySpan`, which reads the folder's statistics: there is no
second pass over the pictures.

The statistics' date range and the days come from the same dates of
the same pictures, so the years of all the folder's dated pictures lie
between its two years, and some picture has each of them. The two
years then answer a search by year (`folderYearMatches`):

| Search              | Finds the folder when                                  |
|---------------------|--------------------------------------------------------|
| `year=N`            | N is its first or its last year, or, for an N between them, one of its days is of N |
| `year!=N`           | its first or its last year is not N                    |
| `year<N`, `year<=N` | its first year is before N (or is N)                   |
| `year>N`, `year>=N` | its last year is after N (or is N)                     |
| `no-year`           | one of its pictures has no date                        |

Only `year=N` for an N strictly between the two years, in a folder
that spans three years or more, and the search for pictures without a
date, still go through the days.

### Alternatives

- **The last year read from the statistics on each test**, without a
  stored value (`folderDaySpan`). It needs no new field, but it saved
  only about half of the time for `year=N`, and lost some for
  `year>N` (see below).
- **A lookup of the year among the days**, rather than a walk through
  them, for a year between the two. The days are a map, but the case
  is rare: it needs a folder of three years or more.
- **The years kept outside the folders**, in a map built when the
  library is loaded, as the folders by day are. The years are values
  of a folder, computed with its other values; a field keeps them
  together.

### Measurements

Measured on 2026-12-13 on a shared cloud machine, with the code of
this change in an optimised build (the one without the dev flag), by
a program that is not in the repository. It builds libraries in
memory, of 2,000 and 20,000 folders of 10 pictures each, on 25 years;
the pictures of a folder are on one to three days, except in one
folder in 50, which has a picture in each of three years. The folders
are not named after their dates. Each time is that of asking the
search about every folder once, the median of five passes; the ranges
are those of six runs of the program.

The program tests the folders in three ways: as before this change
("Before"), with the last year read from the statistics on each test
("Derived", the first alternative), and with the code of this change
("Stored"). The three found the same folders in every case. On 20,000
folders, in ms:

| Search (folders found) | Before  | Derived | Stored  |
|------------------------|---------|---------|---------|
| `year=2012` (800)      | 38–63   | 18–25   | 5.5–6.2 |
| `year=2030` (none)     | 42–57   | 31–40   | 6.4–9.6 |
| `year!=2012` (19,200)  | 5.7–8.3 | 4.2–8.1 | 2.1–6.6 |
| `year<2012` (9,600)    | 25–41   | 4.0–6.6 | 2.1–5.1 |
| `year>2012` (9,600)    | 26–37   | 34–47   | 4.3–6.9 |
| `no-year` (none)       | 15–24   | 12–16   | 11–20   |

On 2,000 folders, `year=2012` took 2.7–3.3 ms before, 0.71–1.0 ms
derived and 0.055–0.058 ms stored; `year>2012` took 1.0–1.5, 1.5–2.4
and 0.036–0.061 ms. The search for pictures without a date goes
through the days in all three ways. A first version of the program,
which kept the last years in a list beside the folders rather than in
them, took 0.25–0.28 ms for `year>2012` on 20,000 folders: most of
the time left is in reaching each folder.

### Consequences

- A search by year reads at most two years of each folder, and goes
  through the days of a folder only for `year=N` with N strictly
  inside its span, or for pictures without a date.
- The cache's format changed (a field of the folders), so a cache
  from before this change is not loaded, and the library is scanned
  again.
- The folders of the tests of the search by year and by date, which
  had a year of their own unrelated to their pictures, are now
  finished as the scan finishes them, with that year in their names:
  a folder with dated pictures has the year of the earliest. A year
  after its pictures' would break the bounds that the search relies
  on. The tests that set a folder's year by hand set its end year too.
