# Megapixels in tenths, listed by sensor generation

Date: 2026-12-15. Status: accepted.

## Context

The megapixel count of a picture was searched and counted as the
exact number that its file gives, its width times its height in
millions. Like the exposure settings (see [Exposure settings as steps
of their scales](2026-12-15-exposure-steps.md)), this number is
continuous, and it is not the number a camera is sold by:

- `=` was close to useless: a "24 megapixel" camera gives 24.2 or
  23.9 megapixels, depending on the model, and `megapixels=24` found
  none of them;
- the list page had one row per distinct size, so every camera, crop
  and edited copy made a row of its own.

## Decision

**Counts in tenths.** A megapixel count has a type of its own in
`Exif.MegapixelCount`, which holds the nearest tenth of a megapixel (a
count halfway between two tenths reads as the higher one). A tenth tells
apart the sizes of all cameras, and is the precision that the image page
shows. The folders' statistics hold the tenths of their pictures'
counts, so that a folder search agrees with the search of its pictures.

**A typed count keeps its precision.** A count typed in a search
stands for the counts that round to it: a whole number for every
count from half a megapixel below it to just under half a megapixel
above it (`megapixels=24` finds 23.5 up to 24.4), and a number with a
decimal for its tenth (`megapixels=24.2` finds 24.2 only, which holds
the sizes in the files from 24.15 up to just under 24.25). Every
comparison uses the counts that the typed number stands for:

- `=` and `!=` the counts in it, and those outside it;
- `<` the counts below its lowest one, `<=` those up to its highest;
- `>` the counts above its highest one, `>=` those from its lowest;
- a range `a..b` (in either order) from the lower of the lowest
  counts of its ends to the higher of their highest, so
  `megapixels=23..24` finds 22.5 up to 24.4.

So a search means what it says at the precision that it was typed
with: `megapixels>=24` finds the 23.9 megapixels of a camera sold as
24, and `megapixels<=24` the 24.4 of another. The search keeps the
form that it was typed in (`24` and `24.0` are different searches), so
its address and description show what was asked.

**The list shows groups between the sensor generations.** The list
page shows one row per group, and its links search for exactly the
tenths of the group. The edges are at 1, 2.5, 4.5, 7.5, 11, 14, 19,
23, 28, 34, 43, 55 and 80 megapixels, for fourteen groups, from "under
1 MP" to "80 MP and more". They sit in the gaps between the sizes of
the sensor generations, rather than on round numbers, which cameras
sold at the same size fall on both sides of: 20 MP cameras give 19.96
or 20.16 megapixels, and 16 MP ones 15.9 or 16.08, so groups with
edges at 16 or 20 would split each pair.

The groups exist only on the list page: a search never uses them, so
`megapixels=24` finds 23.5 up to 24.4, not the whole row of 23 to 28.

## Alternatives considered

- **Whole megapixels as the stored count.** It would lose the
  difference between sizes that a list or a search can want (12.0 and
  12.4 megapixels are different cameras), and `=` would still miss the
  cameras on the other side of the half.
- **`=` on the tenth only.** It is the simplest rule, but
  `megapixels=24` would find nothing for most 24 megapixel cameras,
  which is the problem this change is for.
- **Groups of the same size, or on round numbers.** Too fine at the
  top and too coarse at the bottom, and round edges cut through the
  most common sizes.
- **The camera's own size as the picture's group.** A cropped picture
  would sit with its camera rather than with its size. It needs to
  know each camera's size, which is left for later.

## Consequences

- The repository cache format changes (the statistics hold tenths),
  so the library is scanned again after the upgrade.
- An old address with an exact size still works: one with a decimal
  finds its tenth, one with a whole number the sizes that round to it.
- The image page and the viewer still show the size from the file (to
  the tenth and to the hundredth), not the stored count.
