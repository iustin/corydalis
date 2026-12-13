# A date for every folder

Date: 2026-12-12. Status: accepted.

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
