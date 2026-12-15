# Focal lengths in the 35 mm equivalent

Date: 2026-12-15. Status: accepted.

## Context

The focal length of a picture was searched, counted and listed as the
physical focal length of its lens, the exact number that its file
gives. That number says little across cameras: 4.25 mm on a phone and
26 mm on a full frame camera give the same field of view, and a list
of focal lengths mixed both, one row per distinct number. Each
picture also has its focal length in the 35 mm equivalent, from the
file (`FocalLengthIn35mmFormat`) or computed by exiftool
(`FocalLength35efl`, when it knows the camera's crop factor), which is
how photographers compare lenses.

## Decision

**The focal length is the 35 mm equivalent.** The `focal-length`
search, the folders' statistics and the list page use the 35 mm
equivalent, read as the nearest whole millimetre (type
`EquivalentFocalLength`): a millimetre tells apart every lens and zoom
position that matters, and `focal-length=28` finds 27.5 mm up to just
under 28.5 mm. A picture whose file gives no 35 mm equivalent, and
for which exiftool can't compute one, counts as missing: the list
shows it in the row without a value, and `no-focal-length` finds it.
Learning a camera's crop factor from its other pictures, to fill in
some of those, is left for later.

**The physical focal length is a search of its own.**
`physical-focal-length` searches the exact focal length from the file,
as `focal-length` did before. The folders keep no statistics of it,
so its search reads every picture of every folder; a symbol flag,
`sdNamedOnly`, keeps a quick search from trying it unless named, so
that a bare number in a quick search doesn't read the whole library.
Its list page counts the pictures when asked for, and isn't linked
from the home page.

**The list shows the classes of lenses.** The list page shows one row
per class, each starting at its prime and holding the lengths up to
the next one: under 14 mm, 14 to 24, 24 to 35, 35 to 50, 50 to 85, 85
to 135, 135 to 200, 200 to 300, 300 to 500, and 500 mm and longer.
Each row links to the search for exactly its lengths, with a range (or
`<=` and `>=` for the open ends). As for the other number fields, a
search never uses the groups.

## Alternatives considered

- **Keep the physical focal length as `focal-length`, and add the
  35 mm one under another name.** The 35 mm equivalent is the one
  that people compare and list, so it takes the plain name; the
  physical one is for the rarer searches by a lens's own numbers.
- **Statistics of the physical focal length too.** They would grow
  every folder's statistics for a search that is rarely made; reading
  the pictures is fast enough when the search is asked for.
- **Groups with edges between the primes.** The edges would sit in
  the gaps between common lengths (as the megapixel groups do), but
  photographers name the classes by their primes, and a prime starting
  its class keeps the classic names. A phone's 2x camera, near 50 mm,
  may fall on either side of that edge, which matters little.

## Consequences

- The repository cache format changes (the statistics hold whole
  millimetres of the 35 mm equivalent), so the library is scanned
  again after the upgrade.
- An old address with `focal-length` now finds the 35 mm equivalent:
  the changelog asks to change a saved search by a lens's own focal
  length to `physical-focal-length`.
- The pages that show a picture's own focal lengths (the image page,
  the viewer, a folder's list, the lens page's chart) still show the
  exact values from the file.
