# Previous and next in a search

Date: 2026-12-09. Status: accepted. Extended on 2026-12-12 with [a
value tried in its own folders](#a-value-is-tried-in-its-own-folders-2026-12-12),
[stepping by event](#stepping-by-event-2026-12-12), [the folder page
within a search](#the-folder-page-within-a-search-2026-12-12) and [the
image page within a search](#the-image-page-within-a-search-2026-12-12).

## Context

A search keeps its place as one moves through its results: the
viewer goes from one picture that the search finds to the next, across
folders. Above the pictures, some searches have a natural unit of their
own. A search by a year (`year=2015`) is one year of a sequence, and
after looking at it the next question is often the year after.
Before this change the only way there was to edit the address or
search again; nothing on the page led to the neighbouring year.

## Decision

A search **steps** by a term that searches for one value of a symbol
whose values are in an order. The pages of the search (the folders,
as covers or as a list, and the pictures, as a grid or as a list)
have previous and next buttons in their head, which lead to the same
view of the same search (to the first page, for the grid) with the
previous or the next value in place of that one.

**Which term.** The term must be one that all the results meet: the
search itself, or a term of its top-level conjunction (an `All` list,
and the `All` lists in it, at any depth). A term inside an `Any` list
or a `Not` doesn't step: the results don't all have its value, so
"the next value" has no clear meaning. The search must have exactly
one such term. With none, there is nothing to step by; with two (two
years), it is not clear which one the buttons would step, so there
are no buttons rather than a guess. A term that doesn't step doesn't
count as a second one either, such as a comparison (`year>2015`).

**The search a step leads to.** The terms that all the results meet
are taken as one flat list, in their order, and the step puts the
other value in the place of the stepping term in that list. So the
search stepped to has its conjunctions as one list (`a and (b and
year=2015)` leads to the list of `a`, `b` and `year=2016`), with the
same results as the search with the year replaced where it stood. A
search that is one conjunction already, as the searches the pages
themselves build are, keeps its form. (With [the canonical form of a
search](2026-12-12-canonical-search-form.md), every search read from
an address is such a search.)

**Where a step goes.** To the nearest value for which the whole search
finds something; the values for which it finds nothing are skipped. A
button never leads to an empty page. The step is found by asking the
search itself: the symbol gives the values of the library, in order
(all those whose search may find something, and maybe more), and they
are tried one by one, from the one next to the search's own, each
with the search's other terms kept, until a search finds something.
That test stops at the first folder or picture found, and skips the
folders that can't have one, as the search does. The folders' pages
step by what the folder search finds, the pictures' pages by what the
picture search finds, as the two can differ (a folder with pictures of
Ann from one year and of Bob from another has both people in both
years at folder level, but no picture has both). A search that can't
find pictures has no buttons on the pictures' pages. The steps from a
value that finds nothing work the same way, though only a typed
address leads to such a search.

**When the steps are found.** Only when a page shows them, and each of
the two only when it is needed. For the pictures' pages, they are kept
with the search's results in the search cache: the first page that
shows them works them out, and the grid, the list and the other pages
of the same search get them from there until the cache is emptied by
new data. The folders' pages don't use the search cache (they search
on each request), and find their steps on each request too: usually a
few ms, up to tens of ms when no value near the search's own finds
anything (see the measurements below).

**The code.** Three small parts in `Indexer`. `conjuncts` lists the
terms that all the results of a search meet. `neighbours` says, for
a term and a repository, whether the term steps, and if so gives the
values of the library before and after the term's, each list from
the nearest, each value as its label on the buttons and the atom
that searches for it: one equation per symbol that steps, and none
for any other term. `searchSteps` puts them together, given a test
of whether a search finds something: with exactly one term that has
neighbours, each step is the first of them, in order, whose search
(the list of terms with that value in the term's place) finds
something. `folderSearchSteps` and `imageSearchSteps` give it the
folder and the picture test (`searchFindsFolders` and
`searchFindsImages`). As the test is the search itself, a symbol
only says which values it has, never which values a folder or a
picture would be found by. `searchImagesAndSteps` gets the pictures'
results and steps from the search cache (`SearchEntry`, whose steps
are not evaluated with the results).

**The symbols that step.**

- The year, by number. The values are the years of the days of the
  folders' pictures (which each folder keeps), and the folders' own
  years, by which a search by year also finds a folder.

(Since 2026-12-12 the event steps too: see [stepping by
event](#stepping-by-event-2026-12-12).)

The buttons look like the folder page's previous and next buttons,
with the value they lead to in their title. The pages the image grid's
script loads have none.

## Alternatives

**A flag per symbol, and the next value by arithmetic** (2015 to
2016). Rejected: it leads to empty pages for the years without
pictures, and doesn't extend to values that have no arithmetic.

**Stepping through the values of the whole library**, without trying
them. Rejected: `country=CH year=2015` would step to years without any
picture in that country.

**Taking the values from the results of the search without the
term**: searching once without the stepping term, then asking each
folder or picture found which values would find it. Rejected: each
symbol would have to say which values a folder and a picture are
found by, repeating what its search functions decide, and the years
would be read from every picture of every folder found, which costs
more than the search itself (see below). Trying the values one by
one, with the search itself, needs neither.

**Finding the pictures' steps on each page load, without the cache.**
Rejected: each load of the grid or the list would pay for them again,
for buttons that are mostly not pressed.

**Finding the steps only when a button is pressed**, through an
address that searches and then redirects. Not done: with the steps
kept in the search cache, they cost little enough to show on the
buttons where they lead, and to disable the buttons at the ends.

**Picking one of several stepping terms** (the first, or the one of a
preferred symbol). Rejected for now: no rule was obviously right, and
no buttons is easier to explain than buttons that step something
unexpected.

**Describing how a symbol steps in its definition, and replacing the
term where it stands in the search.** A first version gave each
symbol's definition (`SymbolDef`) a description of its stepping (the
value of an atom, the library's values, the atom and the label of a
value, over a type of the symbol's choosing), and found each term
with a function that rebuilt the search around it, so that the search
stepped to had the form of the search stepped from. Rejected as more
machinery than the task needs: every symbol's definition had to say
that it doesn't step, the type of the values had to be hidden, and
the rebuilding was hard to read. One function with an equation per
symbol that steps, and a flat list of terms, do the same; the price
is the form of the search stepped to, and that a new symbol isn't
asked whether it steps.

## Measurements

On a generated library of 2,000 folders of 50 pictures each (pictures
spread over 25 years), in an optimised build, the median of five
runs:

| Search                       | Search (folders / pictures) | Steps (values tried) |
|------------------------------|-----------------------------|----------------------|
| `year=2010`                  | 2.2 ms / 9.6 ms             | 0.01 ms (2)          |
| `year=2010`, with a country  | 0.5 ms / 2.8 ms             | 4–5 ms (10)          |
| `year=2010`, with a city     | 0.4 ms / 0.5 ms             | 3–5 ms (17)          |
| `year=2010`, with a title    | 1.6 ms / 1.5 ms             | 36–37 ms (24, none)  |

Listing the years costs 1–2 ms. The rejected alternative of taking the
values from the results of the search without the term, which reads
the year of every picture of every folder found, took 90 ms for the
folder steps and 120 ms for the picture steps of `year=2010`. A search
whose neighbouring values find nothing tries them all: if that ever
matters, a list of the folders of each year would make each try
cheaper.

## Consequences

Another symbol steps by an equation of its own in `neighbours`: its
values around a term's, in order, with their labels and atoms; the
pages and the rule above need no change. A search with more than one
stepping term has no buttons, which a later rule could refine. The
address of a search stepped to can differ in form from the one it was
stepped from, as described above; were searches kept in one form
everywhere, the two would agree. (They are since [the canonical form
of a search](2026-12-12-canonical-search-form.md).)

## A value is tried in its own folders (2026-12-12)

A step looks for each value only in the folders that have it.

### Context

A step tries the values next to the search's own one by one, each
with the whole search, until one finds something (see "Where a step
goes" above). Each try went over all the folders of the library, so
a step cost as many passes over the folders as it tried values
without finding anything. For the years that was accepted: a library
has few of them, and the measurements above name the remedy for the
day it matters, a list of the folders of each year.

It matters for a symbol whose values grow with the library. The
events are the next symbol to step, and they do: a library with many
folders has many events, and trying each over all the folders costs
the product of the two.

### Decision

Each value comes with its folders: all those in which a search for it
may find something. A step tries a value in these folders only. The
search stepped to has the value's atom among the terms that all its
results meet, so it can't find anything in another folder, and the
steps are the same as before.

In the code, `neighbours` gives each value with its folders (a
`Neighbour`), which it collects in the pass over the folders that
lists the values; `searchSteps` passes them to its test, and the two
tests (`searchFindsFolders` and `searchFindsImages`) take the folders
to look in. The folders of a year are those with a picture of that
year, or with that year as their own.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Trying each value in all the folders, as before | Nothing to collect: a symbol only lists its values | A step costs the values tried times the folders. With the events, whose number grows with the library, that would be up to seconds for one page. |
| The folders of each value kept with the library, made when it is scanned | No pass over the folders when a page loads | More to keep right in the library, for a pass that takes a few ms (see the measurements). It stays possible. |

### Measurements

Measured on 2026-12-12 on a shared cloud machine, with the code of
this change in an optimised build (the one without the dev flag), by
a program that is not in the repository. It builds a library in
memory: 2,000 folders of 50 pictures each, the pictures of a folder
on one to three days of one of 25 years, with countries, cities and
titles spread over them. A larger library has 4,000 such folders.
Each time is the median of five runs, and the ranges are those of
five repeats of the whole measurement (three for the larger library).

"All folders" is the way described under Context, which the program
does with the code's own two tests: it lists the years as the code
did, and tries each in all the folders. "Own folders" is
`folderSearchSteps`. Both include the pass that lists the years,
which the table of the first measurements above leaves out. The times
are those of the folders' steps; the pictures' steps took about as
long. The two ways gave the same steps in every case.

On the smaller library:

| Search                              | Years tried | All folders | Own folders |
|-------------------------------------|-------------|-------------|-------------|
| `year=2010`                         | 2           | 4–6 ms      | 3–5 ms      |
| `year=2010`, with a country         | 10          | 7–12 ms     | 4–6 ms      |
| `year=2010`, with a city            | 17          | 8–11 ms     | 4–5 ms      |
| `year=2010`, with a title (no step) | 24          | 34–41 ms    | 5–7 ms      |

On the larger library, the year with a title took 180–270 ms over
all the folders and 24–26 ms over its own. That is more than twice
the times of the smaller library: a pass over more folders was also
slower for each folder.

What is left is the pass over the folders that lists the years with
their folders, which reads the days of every folder. In these runs it
took 3–5 ms on the smaller library and 12–15 ms on the larger, either
way: it is nearly all of the time of `year=2010`, where the first
year tried is found. (The first measurements above have 1–2 ms for it
on the smaller library, from another program on another day.)

### Consequences

- The cost of a step no longer grows with the number of values times
  the number of folders: a value costs a look at its own folders, and
  all the values together cost at most a look at each folder once for
  each of its values.
- A symbol that steps gives the folders of each of its values.
- The pass that lists the values is still made for each page that
  shows the steps of the folders (those of the pictures are kept in
  the search cache).

## Stepping by event (2026-12-12)

A search by the name of one event steps to the neighbouring events.

### Context

Only the year stepped. A search by an event (`event=Rome`) is also
one of a sequence: one event among the events of the library, and with
a kind (`kind=trip`) one trip among the trips. The rule above was
written so that another symbol only has to give its values in an
order (each with its folders, since the part above). Stepping by
event waited until the `event` search was settled:
it also matched the people of an event, and a person has no place in
an order of events. Since [the event atom matches the name
only](2026-12-04-event-kinds-and-categories.md#the-event-atom-by-name-only-2026-12-12),
a search for a whole name is a search for one event.

### Decision

The event is the second symbol that steps, by an equation of its own
in `neighbours`. The rule for which term steps and where a step goes
is the one above, unchanged.

**Which term.** A search for the whole name of an event that some
folder declares (`event=Rome`). A search by a part of a name
(`event=~rome`) can find several events, and a name that no folder
declares has no place among the events: neither steps, and neither
counts as a second term that does. (A year that no folder has does
step: it has a place among the years.) A search by a year and an
event, or by two events, has two terms that step, and so no buttons.

**The order.** The events are in the order in which they start: each
when the earliest of the folders that declare it does (a folder
starts with its first picture, at that picture's date and time), and
those that start together by name. An event none of whose folders has
a date comes after all the dated ones, as folders without a date do
in the lists of folders.

**The values.** The names of all the declared events, each with the
folders that declare it, found in one pass over the folders, which
reads each folder's event and date and none of its pictures. As for
a year, a step goes to the nearest of them with which the whole
search finds something. So with a kind in the search
(`kind=trip&event=Rome`), the buttons step through the trips.

**The pages.** The folders' pages have the buttons, with the name of
the event that each leads to in its title. A search by event finds
folders only, so the pictures' pages have none.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Stepping through the folders that share the event's name | An event of several folders is walked folder by folder | The search by an event already finds all its folders: the step at the level of the search is to another event. |
| The order of the list of events, by name | One order for the list and the buttons | Events happen in time: the neighbour looked for is the event before or after, not the next in the alphabet. |
| Stepping from a part of a name | More searches step | Such a search can find several events, so it has no one place to step from. |

### Measurements

Measured with [the part
above](#a-value-is-tried-in-its-own-folders-2026-12-12), in the same
way and on the same two libraries. In them, one folder in four
declares an event of its own (500 and 1,000 events), one in ten of
them a birthday and the others getaways. "All folders" was never the
code: the program does it, to compare. The times are those of the
folders' steps, and include the pass that lists the events. On the
smaller library:

| Search                            | Events tried | All folders | Own folders |
|-----------------------------------|--------------|-------------|-------------|
| One event                         | 2            | 0.6–0.7 ms  | 0.5–0.6 ms  |
| One event, with its kind          | 4 or 5       | 0.5–0.7 ms  | 0.4–0.6 ms  |
| One event, with a title (no step) | 499          | 680–750 ms  | 1–2 ms      |

The search with a kind was measured for a birthday (5 events tried)
and for a getaway (4). On the larger library, the event with a title
(999 events tried) took 5–6 s over all the folders and 4–8 ms over
its own, and an event with a country, where 187 events were tried
before one was found, took 220–310 ms and 2–5 ms. The pass that lists
the events with their folders is nearly all of the time of the first
two rows: under 1 ms on the smaller library, about 2 ms on the
larger.

### Consequences

- Folders that declare an event of the same name are one event, here
  as in the search and in the list of events. An event that comes back
  under one name (a birthday each year) has one place in the order,
  where it first starts, and its search finds the folders of all the
  years.
- The order of the buttons (by time) differs from the order of the
  list of events (by name).
- A search by a year and an event had the buttons of the year, and
  has none now.
- Whether an event steps depends on the library (a folder has to
  declare the name), so the pass that lists the events is made for
  every folders' page whose search has the whole name of an event
  among its terms, also when the page then has no buttons (a year and
  an event). The pass of a year is made only when its buttons are
  shown.

## The folder page within a search (2026-12-12)

The previous and next buttons of a folder's page step through the
folders that the page's search finds.

### Context

The steps above move a search from one value to the next. Below
them, the page of a folder has previous and next buttons of its own,
which stepped through the library whatever search the page was
reached from: to the folders before and after it by name, among all
the folders, and without the search. From a folder found by a search
for vacations, the next folder was thus any folder, and the search
was gone. The viewer does stay within its search: it goes from one
picture that the search finds to the next.

### Decision

Reached from a search, the folder's page steps within it and keeps
it. Its buttons lead to the folders that the search finds, before and
after this one, in the same view (the grid, the list or the details).
With `kind=vacation`, they lead from one vacation to the next.
Without a search they step as before, by name.

**A folder opened from a page that shows everything has a search**
too: the views of the folders, and the viewer, the grid and the list
of all the pictures, write the search for everything (`all=0`) on
their links. Such a folder steps through all the folders in the
order of the views. The order by name is left to a link that carries
no search, such as that of a folder's event page, or a typed
address.

**The order is that of the views of the folders**: by date, the
folders without a date last, and by name within a day. The views get
the folders of a search by name, and `groupFolders` puts them in the
order of their days. The list sorts its rows again in the browser, by
date and then by the name shown, whatever its case: two folders of
one day can be in the other order there.

**From a folder that the search doesn't find**, the buttons lead to
the found ones around its place in that order, rather than to
nothing. Such a folder is reached from a page of a search's pictures
(the viewer, the grid, the list, or the page of an image) when the
search finds pictures in it without finding the folder, as a negated
search can; or by a typed address.

**How the folders are found.** The page doesn't search all the
folders. It goes over them once (`folderNeighbours`), and asks the
search only about a folder that is nearer than the nearest one found
so far on its side. It goes outward from the folder by name: names
often follow the dates, the nearest folders by date are then met
first, and the search is asked about no folder beyond the first that
it finds on each side.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Stepping through the library as before, keeping the search on the way | The neighbours in the library stay one press away | A step to a folder that the search doesn't find leaves the search in all but name, and nothing leads back into it. Leaving a search is a matter of how a search is shown and cleared, which is not decided here. |
| Two pairs of buttons, one for the library and one for the search | Both ways are there | Two pairs of arrows with different meanings, side by side, are hard to tell apart. |
| The order by name within a search too | One order for the buttons, with and without a search | The folders of a search are listed by date, so the next folder of the buttons would not be the next one of the list that the page was reached from. |
| Searching all the folders, and looking the folder up among those found | The least code: the search of the views of the folders, as it is | Every load of the page pays for the whole search, to draw two links: up to tens of ms for a search by person (see the measurements). |
| One pass over the folders in the order of their names, not outward | No split of the folders around this one | With folders named after their dates, every folder before this one is nearer than the last, so the search is asked about all of them (see the measurements). |
| Putting all the folders in the order of the views, and trying them from the nearest | The search is asked about the fewest folders | Sorting all the folders on each load made it slower than the one pass in every case measured, and slower than searching all the folders in four of the six (see the measurements). |

### Measurements

Measured as in [A value is tried in its own
folders](#a-value-is-tried-in-its-own-folders-2026-12-12): the same
program, machine and generated libraries. Each time is the median of
five runs, and the ranges are those of five repeats of the whole
measurement (three for the larger library, and for the folders named
after their dates). The program finds the folders before and after
one folder within a search, in three ways: by searching all the
folders, by sorting them and trying them from the nearest, and in one
pass, with its own copy of the code of `folderNeighbours`. The folder
is among the first of its library by date (and, in the smaller
library, by name), so nearly all the other folders come after it.
Each search is by one value; the person is in some picture of every
folder. The three ways gave the same folders in every case. On the
smaller library (2,000 folders):

| Search (folders found) | Searching all | Sorted, from the nearest | One pass   |
|------------------------|---------------|--------------------------|------------|
| A year (80)            | 3–6 ms        | 3–7 ms                   | 1–2.4 ms   |
| A country (133)        | 0.5–0.8 ms    | 1.3–2.1 ms               | 0.3–0.6 ms |
| A person (all)         | 16–31 ms      | 1.9–3.4 ms               | 0.2–0.6 ms |
| A city (14)            | 0.3–0.8 ms    | 1.6–2.7 ms               | 0.3–0.5 ms |
| A kind of event (50)   | 0.05 ms       | 1.4–2.5 ms               | 0.2–0.3 ms |
| A title (none)         | 2.1–2.5 ms    | 3.9–4.8 ms               | 1.1–1.8 ms |

Searching all the folders by kind took 0.05 ms in every repeat.

On the larger library (4,000 folders), the one pass took 0.9–2.5 ms
for the person, where searching all took 49–51 ms. Its longest time
was 7–8 ms, for the title: nothing is found, so the search is asked
about every folder, as when searching all (6–7 ms). On the smaller
library the pass took less than searching all for the title (1.1–1.8
ms against 2.1–2.5 ms), though it asks about as many folders; why
was not looked into.

The folders of these libraries are not named after their dates. With
the same folders so named, and for the folder in the middle of them,
the pass outward took 0.2–0.8 ms for the person on the smaller
library. A pass over the names in their order, not outward, took
8–14 ms for the same folder: going up through the names, each folder
before this one is nearer than the last, so the search is asked
about all of them.

### Consequences

- Within a search, a folder's page has no link to its neighbours in
  the library: the way there is to leave the search.
- The buttons of a folder's page have two orders: that of the views
  of the folders within a search, and by name without one. As the
  pages that show everything link a folder with a search too, the
  order by name is met only from a link that carries none. It is
  older than this change, and is left as it is.
- `folderNeighbours` has to keep the order of the views of the
  folders, which it doesn't share code with: a test compares the two
  on generated folders.

## The image page within a search (2026-12-12)

The previous and next buttons of an image's page step through the
pictures that the page's search finds, as the viewer does.

### Context

The page of an image has previous and next buttons as well, which
stepped through the images of its folder, by time, without the search
that the page was reached from. The page is opened from the viewer,
or from the name of a picture in a list, beside its link to the
viewer, and it leads back to the viewer. The viewer stays within its
search, and goes on from the last picture of a folder into the next
folder. The folder's page steps within its search since [the part
above](#the-folder-page-within-a-search-2026-12-12).

### Decision

Reached from a search, the image's page steps within it and keeps
it. Its buttons lead to the pictures that the search finds, before
and after this one, as the viewer moves: through the pictures of a
folder by time, then on into the next folder by name (see
`imageNeighbours`). Without a search they step as before, among the
images of the folder.

**A page opened from the viewer always has a search**: the viewer
writes its search on its links, the one for everything (`all=0`)
when it has no other. Such a page moves through all the pictures as
the viewer does. A page without any search is opened by a link that
carries none, such as those between a composite image and its
components, or by a typed address.

**The order is the viewer's, not the folder page's.** From the last
picture of a folder, the image's page can lead into another folder
than the one the folder's page leads to: the folders go by name for
the one, and by date for the other. Each page keeps the order of its
own level, as the viewer and the views of the folders already did.

**From a picture that the search doesn't find**, the buttons lead to
the found ones around its place in the order, rather than to
nothing. Such a picture is a hidden component of a composite image
that the search finds, reached through the list of its folder, or
any picture by a typed address. With a search that finds no pictures
at all, such as one by kind of event, both buttons are disabled; only
a typed address leads there.

**The pictures come from the search cache**, as the viewer's do.

**The names of the pictures in the lists keep the search**, as the
links to the viewer beside them do: in the list of a search's
pictures, and in the list of a folder for the pictures that the
search shows. The page that a name opens then steps within the
search. A list of all the pictures links with the search for
everything, so the page moves there as the viewer does: on into the
next folder, and past the hidden components of composite images,
which a page without any search goes through.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Stepping through the folder as before, keeping the search on the way | The neighbours in the folder stay one press away | As for the folder's page: a step to a picture that the search doesn't find leaves the search in all but name. |
| The found pictures of the folder only | The page stays in its folder, as without a search | The viewer goes on into the next folder. The page would stop where the viewer doesn't, though it is opened from the viewer and leads back to it. |
| The order of the folder's page: the folders by date | The two pages agree at the end of a folder | The image's page would then leave a folder for another one than the viewer does. |

### Measurements

None were taken. The page asks the search cache for the pictures of
its search and looks its picture up among them, which is what the
viewer does for every picture that it shows. As there, the first
page of a search that is not in the cache pays for the search once.

### Consequences

- Within a search, an image's page has no link to its neighbours in
  the folder: the way there is to leave the search.
- Without a search, the page still stops at the ends of its folder,
  where the viewer goes on into the next one.
- The page of an image and the page of its folder can lead into
  different folders (see the decision).
- The path at the top of an image's page leads to the folder without
  the search, as the paths of all the pages are plain addresses; the
  link to the folder in the page's table keeps it.
