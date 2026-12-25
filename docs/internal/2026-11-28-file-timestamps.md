# Smaller time fields

Date: 2026-11-28, with the exif dates on 2026-11-29 and a follow-up
on 2026-12-13. Status: accepted, in [PR
#118](https://github.com/iustin/corydalis/pull/118) (file times), [PR
#119](https://github.com/iustin/corydalis/pull/119) (exif dates) and
[PR #203](https://github.com/iustin/corydalis/pull/203) (dates without
a zone).

The repository keeps two kinds of times: each file's change and
modification times, and each picture's date from its exif. Both used
types from the `time` library that favour exactness and range over
compactness. The file times are now compact; for the exif dates, a
compact type was measured, but only their time zones are shared.

## File times

### Context

Each `File` in the repository keeps the file's change and modification
times (`fileCTime`, `fileMTime`), and the scan's `InodeInfo` keeps the
same two while a folder is being built. They were `POSIXTime` values,
as `stat` gives them through the `unix` package.

`POSIXTime` (`NominalDiffTime`) is a fixed-point number of picoseconds
in an `Integer`. 2^63 picoseconds are only about 107 days, so every
time after April 1970 is a bignum: an `IP` constructor (16 bytes) and
a byte array with a two-word payload (32 bytes with its header), 48
bytes behind the field's pointer, for each of the two times of each
file. The `time` library chooses exactness and an unlimited range over
compactness; for storing many timestamps that costs memory, and
nothing is gained from it here: the file system gives nanoseconds, so
the last three digits are always zero.

The times are read in three places: `fileLastTouch` (the later of the
two, compared with the times of the previews and extracted images to
decide whether they are stale), the scan (the same comparison for the
exif caches, from the `InodeInfo` times), and the file details on the
image page. Both times are kept, and a birth time may be added later,
so the fields stay rather than being reduced to their maximum.

The memory investigation that led to the exif sharing pass (see
[Sharing equal exif values per folder](2026-11-27-exif-sharing.md))
estimated these bignums at about 4 MB on its test library.

### Decision

A new `Utils.Timestamp` module defines `newtype Timestamp = Timestamp
Int64`, nanoseconds since the epoch, with exact conversions from and to
`POSIXTime`. `File` and `InodeInfo` store their two times as unpacked
`Timestamp`s, so each takes one word inside the record and nothing
else on the heap. The times are converted where they are read from
`stat` (`statusMTime`, `statusCTime` and `statusLastTouch`), for the
files and for the cache files alike, and stay `Timestamp`s from there:
the staleness checks (`fileLastTouch` against the previews and
extracted images, the scan against the exif caches) compare `Int64`s
instead of `Integer`s. Only `showTimestamp`, for the image page,
converts back to `POSIXTime`, to format the time.

An `Int64` of nanoseconds covers the years 1677 to 2262, but some file
systems store times beyond them (ext4 up to 2446). Times outside the
range saturate at its ends: a time after it still compares as no
earlier than every time inside it, and a time before it as no later.
The staleness check only compares a file's times with those of its
cache files, which are written now and so are inside the range; for
them, that gives the same answer as the exact times. A file dated 2300
is then newer than its cache files, as it was before. Times finer than
nanoseconds (which `stat` can't give) are rounded towards the past.

### Alternatives

**Keeping only the later of the two times** (one field instead of
two). It saves the same bignums and one more word per file, but loses
information that is shown today, and that would be wanted next to a
birth time later. Rejected.

**A library type**: `clock`'s `TimeSpec` (two `Int64`s, seconds and
nanoseconds), `chronos`' `Time` (one `Int64` of nanoseconds), or
`thyme` (`Int64` microseconds). The first takes two words instead of
one, the second is a new dependency for a ten-line type, and the third
loses precision. Rejected.

**`Word64` nanoseconds** (from 1970 to 2554) or **two words** (seconds
and nanoseconds, no practical limit). The first can't represent files
dated before 1970, which exist (e.g. from badly set clocks or
archives); the second doubles the size to keep exact the times after
2262, which some file systems can store (ext4 up to 2446) but which
only a wrong clock or a deliberate `touch` produces. Saturating at the
ends of an `Int64` keeps the comparisons right for those rare files.
Rejected.

**Reading the times without going through `POSIXTime`.** The `unix`
package only gives the high-resolution times as `POSIXTime`, so the
scan allocates a few temporary bignums per time while converting.
They aren't kept, so it doesn't matter for the repository's memory.

### Measurements

Measured with GHC 9.10.3, `-O2` (the non-dev build's setting),
on a 4-core Intel Xeon (2.1 GHz) cloud machine, ext4, warm page cache.

**Per value**, with a small program creating 200,000 values and
measuring the live heap: a `POSIXTime` from a recent file time takes
48 bytes beyond its pointer; an unpacked `Timestamp` takes none.

**On a library**: main at 0634a62 against this change, on a generated
library of 25,800 pictures and 51,000 files (600 folders of 42 raw and
42 JPEG files, plus a panorama each, made from 12 JPEG templates
tagged with exiftool). A local benchmark program, built without the
dev flag in place of the scanner, loads the repository (from its
cache, or by scanning), and prints the live heap after two major
garbage collections.

| | main | `Timestamp` |
|-|------|-------------|
| Live heap after loading the cache | 44.98 MiB | 40.31 MiB |
| Live heap after a rescan | 45.16 MiB | 40.49 MiB |
| Repository cache size | 51.6 MB | 49.9 MB |
| Loading the cache (3–5 runs) | 1.16–1.37 s | 1.21–1.44 s |

The saving, 4.67 MiB, is the expected 51,000 × 2 × 48 bytes; a heap
profile of the scratch version of this change showed the `IP`
constructors (1.63 MB) and 3.25 MB of byte arrays gone. The load
times are within the noise of each other.

### Consequences

- The library takes about a tenth less memory on this test library;
  the saving is 96 bytes per file, whatever the library.
- The repository cache's shape changes, so its pinned version does
  too, and the first start after upgrading scans the library again.
  The binary exif cache doesn't hold `File`, so it isn't affected.
- Code reading a file's times, or a cache file's, gets a `Timestamp`;
  `Timestamp` has no `Num` instance, so tests build times with
  `Timestamp` (nanoseconds) or `timestampFromPOSIX` instead of number
  literals.
- The exif dates (`ExifTime`, a `ZonedTime`) aren't bignums, but take
  six heap objects each; making them compact as well was planned as a
  second change (see [Exif dates](#exif-dates) below: in the end, only
  their time zones are shared).

## Exif dates

### Context

A picture's date (`ExifTime`, the capture date from its exif) is a
`ZonedTime`: a `ZonedTime`, a `LocalTime`, a `Day` (an `Integer`), a
`TimeOfDay` (whose seconds are a `Pico`, an `Integer` too) and a
`TimeZone`, 144 bytes in six heap objects. The repository keeps one
per picture: the sharing pass (see [Sharing equal exif values per
folder](2026-11-27-exif-sharing.md)) keeps each distinct date of a
folder once, so a raw and its JPEG share theirs, but the dates of
different pictures differ.

The plan was to make them compact as the file times: a day and the
nanoseconds of the day as two unpacked `Int64`s, plus the time zone.
The day keeps an unlimited range, unlike nanoseconds since the epoch
(1677 to 2262): a picture can be of anything, e.g. a document from
1500. Before writing it as a pull request, the numbers were measured
again against the complexity it brings.

### Decision

The date type stays a `ZonedTime`. The sharing pass shares the dates'
time zones instead: most dates of a folder differ, but their zones are
the same few. A new table keeps each zone once, keyed by all its
fields (offset, summer-only flag, name), and a new date takes the
zone kept for an earlier equal zone. Nothing is stored differently, so
neither cache changes.

### Alternatives

**The compact date type** (a day and nanoseconds as unpacked `Int64`s,
plus the zone, shared as above). It saves 2.73 MiB on the test
library, against 0.77 MiB for sharing the zones alone. But it takes
about 150 lines, against about ten:

- Equality and order compare instants, so they have to compute the
  instant by hand, as `zonedTimeToUTC` does (the zone moves the hour
  and the minute, and a leap second's seconds stay in their minute).
- Building a date needs a range check, so it can fail.
- The time sort key of a folder (`ImageTimeKey`) holds the date's
  `LocalTime`, which today is the date's own object. With a compact
  date, the key would build a `LocalTime` for each picture, and the
  change alone takes *more* memory than before (40.76 MiB against
  40.31 MiB). The key then needs a type of its own that holds the
  date itself (a newtype over it, ordered by local time).
- Both the binary exif cache and the repository cache change, so the
  first start re-parses every picture's exif from its JSON cache
  (about 50 s on the test library, instead of the 27 s of a scan).

The extra 1.96 MiB is about 80 bytes per picture. Rejected for that
complexity; it can be reconsidered for larger libraries with these
numbers.

**Nanoseconds since the epoch in one `Int64`** (the file times'
type). One word less per date, but limited to the years 1677 to 2262,
which is wrong for pictures (see the context). Rejected when planning.

### Measurements

Measured as for the file times above (same machine, build, library
and benchmark program; one date per picture), on main at e4b2727,
after the file times change.

| | Live heap after loading the cache | After a rescan |
|-|-----------------------------------|----------------|
| main | 40.31 MiB | 40.49 MiB |
| Compact date type alone | 40.76 MiB | 40.93 MiB |
| Compact date type, zones shared, sort key holding the date | 37.58 MiB | 37.76 MiB |
| Zones shared (the change made) | 39.54 MiB | 39.69 MiB |

The compact date type's repository cache was 48.4 MB, against 49.9 MB.
Loading the cache took 1.16 to 1.29 s with each, within the noise.

Sharing the zones saves 0.77 MiB, which is 32 bytes per date. A
`TimeZone` has three lazy fields: its offset in minutes (an `Int`), a
summer-only flag (a `Bool`) and a name (a `String`, usually empty). An
unshared zone always costs its own constructor, 32 bytes. Its flag and
its empty name cost nothing more, as they point to constants that the
whole program shares. Its offset is a boxed `Int` of 16 bytes, but the
garbage collector replaces a boxed `Int` from -16 to 255 by a shared
constant too, so the usual European offsets (0, 60 and 120 minutes, as
on the test library) are free as well. Any other offset keeps its box,
so for a picture taken e.g. in New York (-300) or India (+330),
sharing saves 48 bytes per date instead of 32.

### Consequences

- The library takes about 2% less memory, with no cache change, so no
  scan or exif re-parsing after upgrading.
- The zones are shared after a scan and after loading the cache
  alike, as both finish each folder with the sharing pass.
- The dates stay `ZonedTime`s, with their library equality and order.

### Follow-up: dates without a zone (2026-12-13)

Many cameras write the capture time without its offset from UTC. The
parser read such a time as UTC, so the pages showed it with "+00:00"
or "UTC", which was wrong for any picture not taken at UTC's offset.

`ExifTime` is now the time on the camera's clock (a `LocalTime`) and
the zone, if the file gives one (a `Maybe TimeZone`), so the pages
show a time without a zone as it is. Treating offset 0 as "unknown"
was rejected: it is wrong for the places at UTC's offset. A date's
zone, when it has one, is still shared. Equality and order still
compare instants, reading a time without a zone as UTC; only the
earliest and latest picture of a camera or a lens use that order, as
the pictures are ordered and dated by the local time. The shapes
change, so both binary caches are built again after upgrading (the
exif one from exiftool's saved output, without running it).

A movie's QuickTime date is UTC by its specification (though some
cameras write a local time), but exiftool gives it without a zone
unless asked to convert it to the zone of the scan; it is now shown
without a zone too.

### Follow-up: the dates of movies (2026-12-25)

What the QuickTime date means depends on the camera: Apple's devices
write UTC, and so do Nikon's newer cameras, while their older ones and
other makers write the local time. It is therefore the last choice, and
no rule guesses its zone:

- Apple's `CreationDate` tag has the local time and the zone.
- Nikon's own fields have the local time (`DateTimeOriginal`), a time
  zone and whether summer time was on. Neither the time nor the
  QuickTime date says the zone; the time zone plus an hour for the
  summer time does, which was checked on movies that also have a GPS
  time or a QuickTime date in UTC.
- Any other movie keeps the QuickTime date, without a zone.

Nikon's movies can have two fields called `TimeZone`: one includes the
summer time, the other doesn't. exiftool gives the last one of a name,
which is the one without it, next to the summer time field. The rule is
the same for Nikon's pictures, which have the same pair of fields.
Canon's fields have the same names, but whether their time zone
includes the summer time isn't known, so they are left alone.
