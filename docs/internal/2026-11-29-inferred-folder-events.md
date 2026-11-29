# Inferred folder events

Date: 2026-11-29. Status: accepted, in
[PR #123](https://github.com/iustin/corydalis/pull/123).

## Context

A folder can declare an event in its `corydalis.yaml` (a name, a kind:
generic, birthday, getaway, grand vacation or work trip, and people).
A folder without one got an inferred event only from the dates of its
pictures: a getaway if they span more than two days, a grand vacation
from a week (`implicitEventFromDateRange` in `Repository.Build`).

Events tell the folders that matter from the rest. A collection can
have a few hundred folders in a year, most of them a few pictures of
an ordinary day, with the occasions among them. A list of a year's
folders is unusable at that size unless the everyday ones can be
folded away, which the redesign of the folders list (planned next)
does: folders with an event get a cover each, the others are grouped
by month.

That only works if the events are known, and declaring them is work
that takes time for a collection of any size. Until it is done, the
only events are the inferred ones, and those missed every occasion of
one or two days: a birthday, a hike, a party.

## Decision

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

## Alternatives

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

## Measurements

None. No library with real folders was at hand to count how many
folders of a year reach 52 pictures. If that turns out to be most of
a year's folders, the number is wrong for that collection, and the
alternatives above (a setting, the camera) are the next step.

## Consequences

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
