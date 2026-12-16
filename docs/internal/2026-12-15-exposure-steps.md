# Exposure settings as steps of their scales

Date: 2026-12-15. Status: accepted.

## Context

The aperture, the shutter speed and the ISO of a picture were searched
and counted as the exact numbers that its file gives. These numbers
are continuous, and they need not be what the camera shows: a value
computed from the APEX tags is the exact power of two, 1/256 s for a
speed marked 1/250 s and f/2.83 (the square root of 8) for f/2.8. So:

- `=` was close to useless: `shutter-speed=1/250` missed the pictures
  recorded as 1/256 s, and a user can't know which of the two numbers
  a file holds;
- the list pages had one row per distinct number, so a library with a
  few cameras had dozens of near-identical rows (1/250 s and 1/256 s,
  f/2.8 and f/2.83), which is more noise than overview.

Cameras set these values in thirds of a stop (some also in halves),
and photographers think in full stops and in a few classic markings
(f/1.4, f/2.8, f/5.6, 1/250 s, ISO 400).

## Decision

**The settings are steps.** Each setting has a type of its own in
`Exif.Exposure`, which holds the nearest third of a stop of a value: the
number of thirds from one second, from f/1 and from ISO 100. A value
becomes a step by rounding three times its base-2 logarithm (six times
for f-numbers, which grow by the square root of two for each stop):
`round (3 * logBase 2 t)` for a time `t`. A value that isn't positive
and finite has no step, and counts as missing.

**The scales are bounded,** about two stops beyond the most extreme
cameras and lenses: 1/320000 s (the fastest shutter, 1/80000 s) to 4
hours (hour-long exposures of the night sky), f/0.35 (the fastest
lenses, f/0.7) to f/128 (large format lenses, f/64), and ISO 1 (below
the slowest films) to ISO 12800000 (the highest extended settings, ISO
3280000). A file's value beyond a bound counts as the step at that end,
while the pages that show a picture still show its exact value; a search
for a value beyond a bound is invalid. The bounds also keep the scales
far from the limits of a floating point number: an unbounded step could
be infinite, and naming it would hang the server on one search, or on
one damaged file.

**Steps are named as cameras mark them.** A table gives the marking of
each step of a scale: 1/250 s, not 1/256 s; f/5.6, not f/5.66. Where
cameras and lenses have no markings (exposures shorter than 1/80000 s or
longer than 30 s, apertures larger than f/0.7, ISO speeds below 10), the
tables go on in the same series (40 s, 50 s, 60 s; ISO 8, 6, 5), so that
every step within the bounds has a short name (except three steps
between ISO 1, 2 and 3, which no whole number falls on). The first and
last names of a table are the bounds of its scale, so a bound changes
with its table alone. A name always reads back as its own step, which
the tests check over the whole scale.

A setting in half stops (1/90 s, f/1.7) falls halfway between two
thirds: its exact value from the APEX tags exactly halfway, give or
take a rounding error, and its marking somewhat closer to the higher
third. A value halfway, or a hair below, reads as the higher third, so
that both forms of most such settings read as the same step (not
Haskell's `round`, which sends a value halfway to the even step).

One exception: the step below f/1 is named f/0.95, and the apertures
from f/0.945 up to f/0.975 count as that step, rather than as f/1
(which rounding would give them). Lenses faster than f/1 are sold as
f/0.95, and a search or a list that put them under f/1 would hide
them.

**Searches and statistics use the steps only.** The search value is
read as a number, and then as its step, so `shutter-speed=1/256`,
`shutter-speed=1/250` and `shutter-speed=0.004` are the same search,
whose canonical address names the step (`1/250s`). A picture matches
when the step of its value matches; the folders' statistics hold the
steps of their pictures' values, so that a folder search agrees with
the search of its pictures. The comparisons (`<`, `>=` and so on)
compare steps.

**A range of values.** Every number search can also ask for a range,
written `a..b` (both ends included, in either order), which is how a
list page links to a group of steps. A range whose ends are the same
value (or the same step: `f-stop=2.8..2.9`) is the search for that
value, so that it has one canonical form.

**The lists show groups of steps.** A list page shows one row per
group of steps, and its links search for exactly the steps of the
group, with a range (or `<=` and `>=` for the open groups at the ends
of the scale). Each group starts exactly at the classic marking that
names it and runs up to the next one, so that no row holds a value on
the far side of its name (a row "30s" that held 20 s would read as
"about 30 s"):

- shutter speeds by full stop, each holding the two thirds slower than
  it (1/250 s holds 1/200 s and 1/160 s), from "faster than 1/16000s"
  to "30s and slower";
- ISO speeds by full stop, each holding the two thirds above it (ISO
  100 holds 125 and 160), with "under ISO 64" and "ISO 64" (64 and 80)
  at the low end, where some cameras have their base ISO, up to "ISO
  25600 and higher";
- apertures by the classic markings, each holding the steps up to the
  next one: under f/1, f/1, 1.2, 1.4, 1.8, 2, 2.8, 3.5, 4, 4.5, 5.6,
  6.3, 8, 11, 16, and f/22 and smaller.

The groups exist only on the list pages: a search never uses them, so
`f-stop=2` finds f/2 only, not f/2.2 and f/2.5, which its row on the
list page holds.

## Alternatives considered

- **Exact values with a tolerance for `=`.** It answers the search but
  not the lists, and the tolerance would differ by setting and by
  value (a fixed tolerance is too wide for fast speeds and too narrow
  for slow ones). Thirds of a stop are the tolerance that cameras
  themselves use.
- **Full stops as the steps.** Too coarse: f/1.8 and f/3.5, common
  maximum apertures, would read as f/2 and f/4, and searches couldn't
  tell 1/320 s from 1/250 s.
- **Half stops.** They lose common markings as well (f/1.8 becomes
  f/1.7, f/3.5 becomes f/3.3), while most cameras use thirds.
- **Groups of the same size on the list pages for the apertures.**
  Thirds group into full stops for shutter speeds and ISO, which are
  how they are marked, but full stops of aperture would hide f/1.2,
  f/1.8, f/3.5 and f/4.5, which photographers do mark and look for.
  The classic markings are an uneven scale, and the list follows it.
- **Groups as the meaning of `=`.** It would make `f-stop=2` find
  f/2.5, which no one means, and the meaning of a search would depend
  on the list's grouping.

## Consequences

- The repository cache format changes (the statistics hold steps), so
  the library is scanned again after the upgrade.
- An old address with an exact value still works, and finds the
  pictures of its step: more than before, as it now also finds those
  recorded with the other number of the same marking.
- The pages that show a picture's own settings (the image page, the
  viewer) still show the exact values from the file.
