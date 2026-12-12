# Event kinds and categories

Date: 2026-12-04. Status: accepted; implemented in three pull requests
(see [the plan](#plan)), of which the first carried this record.
Extended on 2026-12-12 with [the event atom by name
only](#the-event-atom-by-name-only-2026-12-12).

Folder events keep a fixed list of kinds in the code, but the list
gets a second level: each kind may belong to a category, and the code
may later act on the category. Search gets two event atoms where it
had eight. This replaces the list of kinds of
[Folder events and hints](2026-11-29-inferred-folder-events.md),
whose decisions about declared events and hints all stand.

| Kind | Category | Before |
| --- | --- | --- |
| `occasion` (the default) | none | `generic` |
| `anniversary` | `yearly` | new |
| `birthday` | `yearly` | `birthday` |
| `work-trip` | `trip` | `work trip` |
| `getaway` | `trip` | `getaway` |
| `vacation` | `trip` | `grand vacation` |

## Context

A folder can declare an event in a `corydalis.yaml` file: a kind, a
name (the folder's name if left out) and people. Events mark the
folders that are special occasions, so that the lists of folders can
show them apart from the everyday ones. The kind is there to find one
type of occasion: all birthdays, all vacations.

The code had five kinds: generic, birthday, getaway, grand vacation
and work trip. Four things were wrong with it.

**The list of kinds answered three questions at once.** What the
occasion is (a birthday, a trip), how long it was (a getaway or a
grand vacation), and why it happened (leisure or work). One flat list
then has to name combinations, so it is never complete and its
borders feel forced. An anniversary had no kind, and it is not a
birthday. A work trip is a getaway done for work. The one grouping
that existed, "vacation" for getaways and grand vacations together,
was not in the model at all: it was a search atom.

**Search had eight atoms for one concept.** All of them found folders
only.

| Atom | Matched |
| --- | --- |
| `event` | the name of an event of any kind |
| `event-kind` | the kind, one of `generic`, `birthday`, `getaway`, `grandvacation`, `worktrip`, or `noevent` |
| `generic-event`, `birthday`, `getaway`, `grand-vacation`, `work-trip` | an event of that kind whose name or people match the value |
| `vacation` | the same, for a getaway or a grand vacation |

**The atoms were inconsistent.** A grand vacation was spelled `grand
vacation` in the file, `grand-vacation` as an atom and
`grandvacation` as a value of `event-kind`. The `no-` form of a kind
atom (`no-birthday`) was described as "not a birthday event" and
matched nothing. `event` looked at the name only, while the kind
atoms looked at the name and the people.

**What is known about a kind was spread over the code.** Its keyword
in the file, its name in searches, its label, its plural, its icon
and its atom were each stated in a different function, in five
modules (`Types`, `AtomTypes`, `Indexer`, `Handler.Utils`,
`Handler.FolderGroups`). The icon was stated twice, with a test that
compared the two copies. A new kind meant an edit in more than ten
places, and most of that cost came from each kind having an atom of
its own.

One fact shaped the decision. The code did nothing different for one
kind than for another, apart from its label, its icon, its atom, and
the kind that the folder events page suggests first for a folder that
looks like an event. Two features are planned that would change that:
a map for trips, and a count of years for birthdays and
anniversaries.

## Decision

### Kinds and categories

An event stays what it is: the mark that a folder is a special
occasion, with a name and people. What changes is how its kind is
structured.

**Every event has exactly one kind.** The kind with no further
meaning is `occasion`. It is the default when the file names no kind,
and it replaces `generic`, which was a technical word for the same
thing.

**A kind may belong to one category.** A category groups the kinds
that the code can treat alike. There are two levels and no more: a
category has no category of its own.

| Kind | Meaning | Category |
| --- | --- | --- |
| `occasion` | anything worth marking that has no kind of its own, such as a dinner, a party or a concert | none |
| `anniversary` | a date that comes back every year and is no birthday | `yearly` |
| `birthday` | a person's birthday, with the person in the event's people | `yearly` |
| `work-trip` | a trip because of work | `trip` |
| `getaway` | a short trip for leisure, from a long day out to a long weekend | `trip` |
| `vacation` | a real vacation, usually a week or more | `trip` |

**The kinds have one order,** from the smallest event to the biggest,
which is the order of the table above and of the constructors in the
code. Every list of the kinds follows it, in the direction that suits
the place: the selector of a folder's event page goes up, and the
chips of the folders list go down, the biggest first. A category names
its kinds in that order too, and the two categories follow their
kinds: `yearly` comes before `trip`.

**The two categories are the two behaviours that are planned.** A
`yearly` event comes back every year and is counted from a start,
which gives "7th birthday" or "10th anniversary". A `trip` is an
event that happened somewhere else, which a map can show. Neither
feature is part of this design. For now a category only gives search
a way to say "all trips".

**A category is not a kind.** A file cannot declare `kind: trip`.
Every trip is a work trip, a getaway or a vacation, and the category
follows from the kind.

**The length of a trip stays declared.** A getaway and a vacation
differ in how long they were, which the dates of the folder's
pictures could tell. The kind is still stated by hand, so that a
short trip can be marked as a real vacation when it was one.

**Picking a kind in a border case.** A kind says which list the event
belongs in, not everything that is true about it. A team offsite of
three days can be a work trip (it happened because of work) or a
getaway (nobody worked). The right kind is the list in which one
would look for it later, and `trip` finds it either way.

**Adding a kind later** is one constructor, at its place in the order
of the kinds, and one entry in the table of kinds, with or without a
category. Adding a category is a design decision, since a category
exists for the code to act on.

### The corydalis.yaml file

No existing file needs editing. The keys stay `kind`, `name` and
`people`, and `kind: day-to-day` still says that a folder is no
event.

    name: Ten years
    kind: anniversary
    people: [Ann, Bob]

**Each kind has one keyword**, the one in the table above, and the
same keyword is used in the file, in searches and in the pages.
Before, a kind had up to three spellings.

**Reading is as lenient as before.** Case, spaces, dashes and
underscores are ignored, so `work trip`, `Work-Trip` and `worktrip`
are the same kind. Two old keywords are still read:

| In the file | Read as |
| --- | --- |
| no `kind` | `occasion` |
| `generic` | `occasion` |
| `grand vacation` | `vacation` |

**Anything else is an error, as before.** A file with an unknown kind
is ignored and the scan reports it. That includes `yearly` and `trip`,
which are categories.

**Writing uses the new keywords.** The folder events page, which
shows the file for a folder, writes `kind: occasion`, `kind:
vacation` and `kind: work-trip`. A file written by an earlier version
stays valid, and the page shows it with the new keyword when the
folder is opened there again.

### Search

Two event atoms remain, `kind` and `event`. Both find folders only,
as the event atoms did.

**`kind`** takes one value from a fixed set and matches it as a
whole, never as a part. The value is read as in the file: case,
spaces, dashes and underscores are ignored.

| Value | Finds the folders whose event is |
| --- | --- |
| `occasion`, `anniversary`, `birthday`, `work-trip`, `getaway`, `vacation` | of that kind |
| `yearly` | an anniversary or a birthday |
| `trip` | a work trip, a getaway or a vacation |

Any other value is refused, as an unknown value of `event-kind` was.
`kind` has no `no-` form: a folder has no kind exactly when it
declares no event, and `no-event` already says that. The page that
lists the kinds moves from `/list/event-kind` to `/list/event-kinds`,
and its heading reads "Event kinds" where it read "Event types". The
address keeps the word "event" that the atom drops: an atom is typed
next to other words, while an address stands alone and has to say
what it lists (as `/list/image-status` does for the atom `status`).

**`event`** is a text atom, and it looks at the people as well as the
name. (No longer: see [the event atom by name
only](#the-event-atom-by-name-only-2026-12-12).)

| In an address | In a quick search | Finds the folders |
| --- | --- | --- |
| `event=Rome` | | whose event has exactly that name, or that person |
| `event=~rome` | `event:rome` | whose event's name or one of its people contains the text |
| `event=~` | `event:` | that declare an event, of any kind |
| `no-event` | | that declare no event |

The page of the atom moves from `/list/event` to `/list/events`: the
plural, as most list pages have it, and the address where a list of
the events will be looked for. It lists one row per event name, with
the number of folders whose event has that name, and one row for the
folders without an event. The people of the events get no rows,
although `event` matches them too: a list of names and people mixed
would read badly, and the pictures' people have their own list. So a
row's search can find more folders than the row counts, when its name
is also the person of another event. The counts are computed from
the folders when the page is shown, like the list of the folders, so
the repository cache keeps its shape.

**What the old searches become.** The six atoms `generic-event`,
`birthday`, `getaway`, `grand-vacation`, `vacation` and `work-trip`
are removed, and `event-kind` is renamed to `kind`. The old names are
not read any more: the pages build their links from the new atoms,
and an old address is refused like any unknown atom. A quick search
refuses nothing: a word with a removed prefix, such as
`birthday:ann`, is searched as one plain word, as a word with any
unknown prefix is.

| Before | After |
| --- | --- |
| `event-kind=birthday` | `kind=birthday` |
| `event-kind=generic` | `kind=occasion` |
| `event-kind=noevent` | `no-event` |
| `birthday=~ann` | `kind=birthday&event=~ann` |
| `grand-vacation=~rome` | `kind=vacation&event=~rome` |
| `vacation=~` | `kind=getaway&kind=vacation&or`, or `kind=trip` to include the work trips |
| `no-birthday`, which found nothing | `kind=birthday&not` |

**Quick search** keeps its rules: the words are combined with "and",
a word like `kind:trip` names its atom, and a bare word is tried
against every atom.

| Typed | Finds |
| --- | --- |
| `kind:birthday event:ann` | the birthdays whose name or people contain "ann" (before, `birthday:ann`) |
| `kind:trip 2019` | the trips of 2019 |
| `birthday 2019` | the birthdays of 2019, and whatever else matches "birthday" in 2019, such as a keyword |
| `trip`, `anniversary` | the same, for that category or kind |

A bare word finds a kind because `kind` is tried like every other
atom. Since `kind` matches whole values only, `trip` as a bare word
means the category and never "work trip" by its spelling.

Three quick searches get longer or go away. `birthday:ann` becomes
two words. "Vacations and getaways without the work trips" has no
quick form, because quick search has no "or"; the address form above
still says it. And the folders without an event, `event-kind:noevent`
before, can only be asked for in an address (`no-event`), since a
quick search cannot type the `no-` forms of any atom.

**The descriptions of a search** are one sentence per atom, built
from the table of kinds: "is a birthday", "is a trip (a work trip, a
getaway or a vacation)", "event name or people contain rome",
"declares no event". The special wording that only birthdays had is
removed with their atom.

### Pages

The pages change only in their words, icons and links. No page gets a
new part, and categories are not shown anywhere yet.

| Kind | Label, one and many | Icon (Font Awesome) |
| --- | --- | --- |
| `occasion` | Occasion, Occasions | `fa-regular fa-calendar-check`, the generic icon of before |
| `anniversary` | Anniversary, Anniversaries | `fa-solid fa-champagne-glasses`, new |
| `birthday` | Birthday, Birthdays | `fa-solid fa-cake-candles`, as before |
| `work-trip` | Work trip, Work trips | `fa-solid fa-briefcase`, as before |
| `getaway` | Getaway, Getaways | `fa-solid fa-car-side`, as before |
| `vacation` | Vacation, Vacations | `fa-solid fa-mountain-sun`, the grand vacation icon of before |

Where these show:

- **The folder's page** says "Occasion: Team dinner" where it said
  "Event: Team dinner", and "Vacation" for "Grand vacation". The
  people of the event stay links: each leads to
  `kind=birthday&event=Ann`, where it led to `birthday=Ann`.
- **The folders list** keeps its icon per folder and its chips that
  filter by kind. The chips read Vacations, Getaways, Work trips,
  Birthdays, Anniversaries, Occasions and Day-to-day, in that order
  (the kinds from the biggest to the smallest, then day-to-day), where
  the last-but-one read "Other events". A folder that declares nothing
  but looks like an event still shows the kind it looks like: a
  getaway from three days, a vacation from a week, an occasion for
  many pictures.
- **The folder events page** offers the six kinds, from the smallest
  to the biggest, and day-to-day, and suggests `occasion` where it
  suggested `generic`.
- **The home page** lists the kinds, as before, and the page of the
  kinds gives their numbers of folders. The code that removed the
  `noevent` value from the home page's list goes away, since the
  value no longer exists.

The label is "Occasion" and not "Event" for two reasons. The label
teaches the search word: a page that says "Occasion" tells that
`kind=occasion` finds the folder. And "Event" only works for one
folder: next to "Birthdays", a chip reading "Events" would be wrong,
since birthdays are events too, which is why it read "Other events".
One kind would then have three names.

### In the code

The kinds get one table, next to their type, and every other module
reads from it.

```haskell
data EventCategory = YearlyCategory | TripCategory

-- In order, from the smallest event to the biggest.
data EventKind
  = GenericEvent  -- the kind that people read and write as "occasion"
  | AnniversaryEvent | BirthdayEvent
  | WorkTripEvent | GetawayEvent | VacationEvent

-- | All that is known about a kind, stated once.
data KindDef = KindDef
  { kdKeyword     :: !Text    -- "work-trip": the file, searches, page data
  , kdOldKeywords :: ![Text]  -- read in the file only: "generic"
  , kdLabel       :: !Text    -- "Work trip"
  , kdPlural      :: !Text    -- "Work trips"
  , kdIcon        :: !Text    -- Font Awesome classes
  , kdCategory    :: !(Maybe EventCategory)
  }

-- | One equation per kind, so that the compiler reports a kind
-- without a definition (as 'symbolDef' does for search symbols).
kindDef :: EventKind -> KindDef
```

`Event`, `EventCuration`, `EventDecl` and `EventHint` keep their
shape. An event's kind is never missing: an event without a stated
kind is a `GenericEvent`.

**The fallback keeps its name in the code.** `occasion` is the word of
the presentation: the keyword, the labels and the searches. The
constructor stays `GenericEvent`, since for the code this kind is the
fallback, and "generic" says that. The price is the one kind whose
constructor is not its keyword, so that a search of the code for
`occasion` finds the table and not the uses; the table of kinds is
where the two names meet. The other renamed kind has no such role, so
its constructor follows its keyword (`VacationEvent`).

**What the table replaces.** Each row is a function that stated one
fact per kind.

| Before | Module | After |
| --- | --- | --- |
| `eventKindKeyword`, and the list of cases in the YAML reader | `Types` | `kdKeyword`, `kdOldKeywords`, and two readers that compare keywords in the same way: `readFileKind` for the file, which also reads the old keywords, and `readKindKeyword` for the keywords of now |
| `eventKindInfo` (label and atom) | `Handler.Utils` | `kdLabel` |
| `atomIcon` for the six kind atoms | `Handler.Utils` | `kdIcon` |
| `kindName`, `kindPlural`, `kindIcon` | `Handler.FolderGroups` | `kdLabel`, `kdPlural`, `kdIcon`; only day-to-day is still stated there |
| `showEventKind`, `parseEventKind`, `eventKindOp` | `AtomTypes` | `kdKeyword` and the reader of the atom's values (`readKindOp`) |
| `hintKind` | `Types` | the same function, giving a getaway, a vacation or an occasion |

**Search.** Of the eight symbols, `TEvent` and `TEventKind` remain,
the second under the name `kind`. The symbols `TGenericEvent`,
`TBirthday`, `TGetaway`, `TGrandVacation`, `TVacation` and
`TWorkTrip` go, each with its atom, its `symbolDef` equation, its
evaluators and its description, and `matchEvent` with them.

```haskell
-- before: the search value, also used as "the kind of a folder"
data EventKindOp
  = EKGeneric | EKBirthday | EKGetaway | EKGrandVacation | EKWorkTrip
  | EKNoEvent

-- after: only a search value
data KindOp = KindIs !EventKind | KindIn !EventCategory
```

`EKNoEvent` served two purposes. As a search value it is replaced by
`no-event`. As "this folder is day-to-day" in the folders list it is
replaced by a type of that list's own, so that the list no longer
borrows a search type. The statistics by kind become a map from
`EventKind`.

Three details of the search side:

- **A category stays a category.** `KindIn TripCategory` is not
  expanded into its three kinds when it is read, so that the address
  built back from a search says `kind=trip` again.
- **`no-event` asks whether the folder declares an event**, before
  any text is compared. Comparing a missing value against the name
  and each person finds nothing, which is why `no-birthday` found
  nothing. This has a test of its own.
- **One exported list of the values of `kind`**, the kinds and then
  the categories (`kindOps` in `AtomTypes`), next to their keywords
  (`kindOpKeyword`) and their reader (`readKindOp`), which looks a
  text up in that list. The tests go through it, and the planned
  search language can read it.

**Tests that keep the table honest**, each checked to fail when the
code is broken on purpose:

- every keyword, old ones and category names included, names exactly
  one thing once case, spaces, dashes and underscores are ignored;
- every kind is written to a file and read back as itself, and the
  same through a search address;
- each old keyword reads as its new kind;
- a search by a category finds exactly the kinds that the table puts
  in it.

**The repository cache.** The kind and the statistics by kind are
part of the cached repository, so the pinned format version changes:
with the statistics in the first pull request of the plan below, and
with the kinds in the third. The first start after each ignores the
old cache and scans the library once. No migration code is needed.

## Alternatives

| Alternative | What it would give | Why not |
| --- | --- | --- |
| Kinds listed in the site's configuration, each with a label, an icon and a category | A new kind without a new build, and kinds that differ per site | It adds a configuration section with its validation, turns kinds into checked text that the compiler no longer checks, and raises the question of what scanned data means after the configuration changes. No site is known to need kinds that the code lacks. It stays possible later: with one table as the source, moving that table is a contained change. |
| The kind as free text | Any kind at once | A typing mistake silently makes a new kind, and the code has nothing to act on. |
| The flat list of before, plus `anniversary` | The smallest change | The forced borders and the ad-hoc `vacation` atom stay, and the planned map and count of years have nothing to attach to. |
| One trip kind, with the length taken from the dates of the pictures | No border to decide between a getaway and a vacation | The border becomes a number chosen at each search, and a short trip that was a real vacation cannot be marked as one. Stating the kind is preferred. |
| Several kinds per event ("trip" and "work") | A work trip is a trip and work, with no combined kind | More to declare for every event and more to explain. One kind and its category cover the searches that are wanted. |
| Kinds nested to any depth | Groups within groups | Nothing needs more than two levels, and a fixed top level gives the code a real type to match on. |
| No name for the default kind: the kind is optional and `no-kind` finds the events without one | No word to choose | Quick search cannot type the `no-` forms, and the model gets an optional field. With `occasion` the default is a kind like the others. |
| Keeping the per-kind atoms as shorthands, so that `birthday:ann` still works | The shortest form of a common search | Each such atom is the cost that this design removes, and a new kind would again need one. |
| Quick search trying an unknown prefix as a kind name | `birthday:ann` without the atoms | A silent second meaning for a prefix makes a mistyped atom name search for something else. |
| Reading the old addresses through a fixed mapping | Old links keep working | The pages build their links anew, and folder events are still marked as work in progress in the manual. |
| A third category for the trips of leisure | `vacation` and `getaway` together, without the work trips | The search is not needed often enough, and the address form can still say it. |

## Measurements

None. The design changes names and structure and has no effect on the
time or the memory of a scan or of a search that would need
measuring.

## Consequences

For someone using the application:

- No `corydalis.yaml` needs editing, and the first start of the new
  version scans the library once.
- The pages say Occasion and Vacation where they said Event and Grand
  vacation, and `anniversary` can be declared.
- The word "vacation" narrows. The `vacation` atom found getaways and
  grand vacations together; `kind=vacation` finds only the real
  vacations, and `kind=trip` is the wider search.
- A saved search address that uses `event-kind` or one of the six
  removed atoms stops working, with the usual message for an atom
  that cannot be parsed. It has to be made again with `kind` and
  `event`.
- `event` can find more than before, since it also looks at the
  people.

For development:

- A new kind is one constructor and one table entry, and the compiler
  points at a missing entry. Where the constructor is placed is where
  the kind shows in every list.
- Behaviour that depends on what an event is goes on the category, not
  on the kind. A count of years belongs to `yearly`, and a map to
  `trip`.
- For a text search language, the kind is a closed set of values
  known at compile time, like the season. Reading a search does not
  depend on the library, and six atoms fewer have to be defined.

Not part of this design:

- **The count of years for yearly events.** It needs the year the
  count starts from (a birth, a wedding), which no file states. Where
  that comes from is a design of its own.
- **A map for trips.** It depends on the locations of the pictures
  more than on the kind, and on showing a map in an application that
  works offline.
- **Showing categories on the pages**, as chips or as groups in the
  folders list.
- **Event atoms that find pictures.** They find folders only.

## Plan

Three pull requests, in this order, each usable on its own.

| # | Pull request | What changes for a user | Status |
| --- | --- | --- | --- |
| 1 | **Two event atoms.** Remove the six per-kind atoms, rename `event-kind` to `kind`, make `event` match the people too, replace the `noevent` value with `no-event`. The folder page's links and the home page follow. The folders list gets its own type for "the kind of a folder". The statistics by kind count events only, which changes the cache version. | Search only, as in "Search" above, still with the five kinds of before; one scan of the library at the first start | done (pull request 156) |
| 2 | **One table of kinds.** `KindDef` for the five kinds; the file's keywords, the labels, the plurals and the icons are all read from it; one keyword per kind, read leniently. | The spelling of the kind in addresses, in the list of kinds and in the file that a folder's event page shows (`grand-vacation`, `work-trip`) | done |
| 3 | **Categories and the new names.** `EventCategory`, `kind=yearly` and `kind=trip`, `generic` to `occasion`, `grand vacation` to `vacation` with the old keywords still read, the new `anniversary`, the cache version again. | The rest of this design | done |

Search comes first because it removes code that the other two would
otherwise have to carry through their changes. The table comes before
the new names so that the renames and the new kind are each one edit
in one place.

The kind of a folder is also data in the pages: the `data-kind`
attributes of the folders list and its scripts (`DAY_TO_DAY` in
`js/folders-logic.ts`) carry the keywords. The first pull request
therefore changes those scripts and their tests for `noevent`. The
keywords that the later two rename change the pages' data only, as no
script names a kind of event.

## The event atom by name only (2026-12-12)

A change to the `event` atom: it matches the name of the event only,
no longer its people.

### Context

`event` matched the name of an event or one of its people (see
["Search"](#search) above), as the atoms of the kinds had before it:
`kind=birthday&event=Ann` found the birthdays of Ann whatever they
were named, and each person on a folder's page was a link to such a
search.

One atom for two things did not hold up:

- A search for "Ann" as an event found the event named Ann, and also
  every event that Ann was merely part of.
- The atom could not be described or listed simply. Its description
  read "event name or people contain rome". The list of events has a
  row per name, so the search of a row could find more folders than
  the row counted, when its name was also a person of another event.

### Decision

`event` matches the name of the event, whole or by a part of it. The
forms for every declared event (`event=~`) and for none (`no-event`)
stay as they were.

| In an address | In a quick search | Finds the folders |
| --- | --- | --- |
| `event=Rome` | | whose event has exactly that name |
| `event=~rome` | `event:rome` | whose event's name contains the text |

The people of an event are not searched. A folder's page shows them
as plain names, in one line, where it had a link for each. The
description of the atom reads "event name contains rome". In the list
of events, the search of a row finds exactly the folders that the row
counts.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| A second atom for the people of an event | The events of a person stay searchable | One more atom for one field of one kind of folder, next to the atom for the people in the pictures, which finds the pictures of a person in any folder. |
| Keeping the people in the atom, and listing them among the events | The list and the atom would agree | A list of names and people mixed reads badly, and the search for a name would still find the events that a person of that name was part of. |

### Consequences

- A search that gave a person as the event (`kind=birthday&event=Ann`)
  finds only the events of that name. An event that should be found
  by a person says so in its name.
- The quick search `kind:birthday event:ann` looks at the names of the
  birthdays only.
