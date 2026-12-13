# Previous and next in a search

Date: 2026-12-09. Status: accepted. Extended on 2026-12-12 with [a
value tried in its own folders](#a-value-is-tried-in-its-own-folders-2026-12-12)
and [stepping by event](#stepping-by-event-2026-12-12), and on
2026-12-13 with [the folder page within a
search](#the-folder-page-within-a-search-2026-12-13), [the image
page within a search](#the-image-page-within-a-search-2026-12-13) and
[the viewer within a search](#the-viewer-within-a-search-2026-12-13).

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
in the lists of folders. (Since 2026-12-12, every folder has a date,
a day without a time, so every event starts on a day, and the events
of a day are in the order of their names: see [A date for every
folder](2026-12-12-folder-dates.md).)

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

## The folder page within a search (2026-12-13)

The previous and next buttons of a folder's page step through the
folders in the order of the folders' views, by day and then by name,
and within the page's search: through the folders that it finds.

### Context

The steps above move a search from one value to the next. Below
them, the page of a folder has previous and next buttons of its own
(see [The page of a
folder](2026-11-29-folders-views.md#the-page-of-a-folder-2026-11-30)),
which stepped through the library whatever search the page was
reached from: to the folders before and after it by name, among all
the folders, and without the search. From a folder found by a search
for vacations, the next folder was thus any folder, and the search
was gone. The viewer does stay within its search: it goes from one
picture that the search finds to the next.

The order by name was also the order of no page that shows folders:
the folders' views show them by day, then by name. The two orders
agree only where every folder is named after its date.

Since [A date for every folder](2026-12-12-folder-dates.md) every
folder has a day, and since [The folders by
day](2026-12-13-folders-by-day.md) the repository keeps its folders
in the order of the views, so that this page can find a folder's
neighbours there.

### Decision

**The buttons have one order, in every case**: that of the folders'
views, by day and then by name (`folderDayKey`). It doesn't depend
on a search, or on how the page was opened: the next folder of the
buttons is the next one of the views.

**Reached from a search, the page steps within it and keeps it.** Its
buttons lead to the folders that the search finds, before and after
this one, in the same view (the grid, the list or the details). With
`kind=vacation`, they lead from one vacation to the next. A request
without a search has the search for everything, so a page without a
search steps through all the folders, with the same code.

**The pages that show everything link a folder with a search** too:
the views of the folders, the viewer and the list of all the pictures
write the search for everything (`all=0`) on their links to a folder.
The folder's page steps as one without a search does, and keeps
`all=0` on its own links.

**The list of the folders can differ within a day.** It sorts its
rows again in the browser, by date and then by the name shown,
whatever its case: two folders of one day can be in the other order
there.

**From a folder that the search doesn't find**, the buttons lead to
the found ones around its place in the order, rather than to nothing.
Such a folder is reached from a page of a search's pictures (the
viewer, the list, or the page of an image) when the search finds
pictures in it without finding the folder, as a negated search can;
or by a typed address.

**How the folders are found.** `folderNeighbours` splits the folders
by day (`repoDirsByDay`) at the folder's key, and takes on each side
the first folder that the search finds, going away from the folder.
The search is asked only about the folders from this one to the ones
that the buttons lead to. Nothing is sorted, and the folders are not
all gone through: the split takes a number of steps that grows with
the logarithm of the number of folders, and the two sides are read
only as far as needed.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Stepping through the library as before, keeping the search on the way | The neighbours in the library stay one press away | A step to a folder that the search doesn't find leaves the search in all but name, and nothing leads back into it. Leaving a search is a matter of how a search is shown and cleared, which is not decided here. |
| Two pairs of buttons, one for the library and one for the search | Both ways are there | Two pairs of arrows with different meanings, side by side, are hard to tell apart. |
| The order by name for a page without a search (the first version of this change) | Such a page steps as it did before | Two orders for one pair of buttons, one of them the order of no page that shows folders. As the pages that show everything link a folder with a search, the order by name was met only from a link without one, which was hard to explain. Its lookup by name saves nothing that matters: the neighbours by day of a page without a search take under 0.002 ms (see the measurements). |
| Reading the list of the folders that the search finds, as the folders' views get it, up to the folder after this one | The least code: the list of the views, as it is | The search is asked about every folder before this one, on every load of the page: 24–29 ms for a search by person on 20,000 folders, where the split takes under 0.002 ms (see the measurements). |
| One pass over all the folders, outward from this one by name, asking the search only about a folder that is nearer than the nearest found so far (the first version of this change, from when the repository had its folders only by name) | It needs the folders only by name | It reads the place of every folder on every load, whatever the search: 2.4–3.4 ms on 20,000 folders in the cases where the split takes under 0.02 ms (see the measurements). |
| Putting all the folders in the order of the views on each load, and then the split | The repository keeps its folders once | The sorting is paid on every load: 28–34 ms on 20,000 folders (see the measurements). The repository pays it once per scan instead (see [The folders by day](2026-12-13-folders-by-day.md)). |

### Measurements

Measured on 2026-12-13 on a shared cloud machine, with the code of
this change in an optimised build (the one without the dev flag), by
a program that is not in the repository. It builds libraries in
memory, of 2,000, 4,000, 10,000 and 20,000 folders of 10 pictures
each: the pictures of a folder on one to three days of one of 25
years, with countries, cities, people and titles spread over them,
and an event declared by one folder in four, one in ten of them of
the kind searched for. The folders are not named after their dates.
The 2,000 folders have a day each; the larger libraries have their
folders on 2,100 days, about ten to a day in the largest. Each time
is the median of five calls, and the ranges are those of three runs
of the program.

The program finds the folders before and after one folder in four
ways:

- "By day" is `folderNeighbours`, the code of this change.
- "Whole list" reads the list of the folders that the search finds,
  as the folders' views get it (`foldersFoundByDay`), up to the folder
  after the page's one.
- "Sorted" puts all the folders in the order of the views on each
  call, and then does what `folderNeighbours` does.
- "One pass" is a copy of the first version of `folderNeighbours`
  (see the alternatives).

The four gave the same folders in every case.

**A page reached from its search.** The folder is the middle one of
those that the search finds; each search is by one value, and the
person is in some picture of every folder. On 20,000 folders, in ms:

| Search (folders found) | Whole list | Sorted | One pass | By day      |
|------------------------|------------|--------|----------|-------------|
| Everything (20,000)    | 2.9–3.5    | 29–32  | 2.9–3.3  | under 0.002 |
| A year (800)           | 11–13      | 29–33  | 2.8–3.4  | under 0.002 |
| A country (1,333)      | 3.0–3.5    | 28–32  | 2.8–3.1  | 0.005–0.006 |
| A person (20,000)      | 24–29      | 29–33  | 2.6–3.1  | under 0.002 |
| A city (134)           | 1.1–1.3    | 28–31  | 2.4–3.3  | 0.014–0.018 |
| A kind of event (500)  | 0.3–0.4    | 28–34  | 3.0–3.2  | under 0.002 |

On the three smaller libraries, "By day" took under 0.006 ms in each
of these cases. Times this short are near the limit of what the clock
tells of one call: the mean of 1,000 calls in a row was under 0.04 ms
for every case and library.

**A side on which the search finds nothing.** The search is then
asked about every folder of that side. `folderNeighbours` took, in
ms:

| Case                                    | 2,000 folders | 4,000       | 10,000  | 20,000    |
|-----------------------------------------|---------------|-------------|---------|-----------|
| A year, from the last folder it finds   | 0.8–1.0       | 1.6–2.2     | 5.0–5.9 | 15–18     |
| A city, from the last folder it finds   | 0.05–0.09     | 0.5         | 1.2–1.3 | 3.7–4.2   |
| A kind, from the last folder it finds   | 0.004–0.005   | 0.009–0.011 | 0.02    | 0.05–0.08 |
| A title that no folder has              | 0.2–0.3       | 0.8–1.1     | 3.2–3.5 | 7.2–7.4   |

The title was tried from the middle one of all the folders. On 20,000
folders, the whole list took 31–35 ms for the year and 7.7–8.1 ms for
the title, and the one pass 15–19 ms and 7.4–7.8 ms. For the title,
every way asks the search about every folder. For the year,
`folderNeighbours` and the one pass ask it about the folders after
the page's one; the whole list also asks it about all those before,
and takes twice as long.

On such a side nearly all the time goes to the search saying no to
each folder in turn. A no from the search by year costs the most: it
checks the year of every day on which a folder of another year has
pictures. (Since [the year of the last
picture](2026-12-12-folder-dates.md#the-year-of-the-last-picture-2026-12-13),
it reads two years of most folders instead.)

### Consequences

- Within a search, a folder's page has no link to its neighbours in
  the library: the way there is to leave the search.
- Without a search, the buttons of a folder's page changed their
  order, from the folders' names to their days. Where every folder is
  named after its date, the two are the same.
- A search that finds no folder on one side of this one is asked
  about every folder of that side: the page then costs what the
  search does on those folders (see the measurements), which is the
  most that it costs.
- The order of the buttons is that of `repoDirsByDay`, which the
  folders' views read too (`foldersFoundByDay`). A test still compares
  the buttons with the list of the views on generated folders, and
  finds the list in another way: by sorting the folders by day.

## The image page within a search (2026-12-13)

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
above](#the-folder-page-within-a-search-2026-12-13).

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
a typed address leads there. (Since [the viewer within a
search](#the-viewer-within-a-search-2026-12-13), any picture of a
folder reached from a search is linked with the search, and a search
that finds no pictures counts as the one for everything.)

**All the views of the page step the same way.** The page has three
views (see [Where an image's exif comes
from](2026-12-12-exif-merge-sources.md)), which share the buttons:
they lead to the same view of the neighbouring picture. The tabs of
the views keep the search that the page was reached with, also when
it doesn't find the picture, so that changing the view doesn't change
where the buttons lead. Only the links to the viewer drop the search,
and only when it doesn't show the picture (`searchShowsImage`; it
does show a hidden component of a composite image that it finds), as
the viewer refuses a picture that is not part of its search. (No
longer since [the viewer within a
search](#the-viewer-within-a-search-2026-12-13), which shows any
picture.)

**The pictures come from the search cache**, as the viewer's do.

**The names of the pictures in the lists keep the search**, as the
links to the viewer beside them do: in the list of a search's
pictures, and in the list of a folder for the pictures that the
search shows. The page that a name opens then steps within the
search. A list of all the pictures links with the search for
everything, so the page moves there as the viewer does: on into the
next folder, and past the hidden components of composite images,
which a page without any search goes through. (Since [the viewer
within a search](#the-viewer-within-a-search-2026-12-13), the list of
a folder keeps the search for all its pictures.)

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
  link to the folder under the image's name keeps it.

## The viewer within a search (2026-12-13)

The viewer shows any picture of a folder within the search that it is
given, also one that the search doesn't find, and the pages keep their
search on all their links to the viewer and to the pages of pictures.

### Context

The viewer showed a picture only if its search shows it, and answered
"not found" otherwise. Every page that links its pictures to the
viewer had to know which of them the search shows, and drop the
search from the links of the others: the folder's page (its grid, its
list and its slideshow) and the image's page (its preview and its
button to the viewer). Both pages asked the search about all the
pictures of the folder on every load with a search
(`searchShowsImage`), and had a second set of parameters for these
links (`pgPicParams` and `ipViewerParams`), beside the search that
their other links keep.

Since [the part above](#the-image-page-within-a-search-2026-12-13),
the image's page steps from a picture that the search doesn't find to
the found pictures around it. The viewer finds a picture's neighbours
the same way, by its place in the order (`imageNeighbours`): only the
refusal kept it from doing so.

### Decision

**The viewer shows any picture of a folder within its search.** Its
previous and next are the pictures that the search finds around it,
as on the image's page. Only a picture that doesn't exist is not
found.

**Every link to the viewer or to an image's page keeps the search of
its page.** The folder's page and the image's page have one set of
parameters each, the search, for all the links that keep it; the links
between a composite image and its components, and the path at the top
of an image's page, still have none. A picture of a folder reached
from a search opens in the viewer within the search, whether the
search finds it or not; before, a picture that the search doesn't find
opened without it, among all the pictures.

**A search that finds no pictures counts as the search for
everything**, in the viewer and on an image's page reached with a
search (`viewerSearch`). Such a search is one for folders, such as by
kind of event, which never finds pictures; or one for pictures that
finds none, such as one for two people who are in a folder but on
different pictures of it. The pages would otherwise show a picture
with nothing to step to; they go by the search for everything
instead, as the viewer does without a search, and write it (`all=0`)
on their links.
Whether the search finds pictures is read from its results, which
the pages read anyway.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Keeping the refusal, and the links that drop the search | A picture that the search doesn't find opens among all the pictures, as before | Each page that links pictures has to know which of them the search shows, and a second set of parameters for those links. |
| The viewer showing the nearest picture that the search finds, instead of the one asked for | The viewer always shows a found picture | A click on a picture would open another one. The links would still have to know which pictures the search shows, to avoid that. |
| A search that finds no pictures kept as it is | The viewer keeps the search that it is given | The viewer is stuck on one picture, which an ordinary link from a folder's page found by such a search leads to. |
| Telling a search that can't find pictures by its terms (`atomFindsFiles`), rather than by its results | Known before searching | It misses a search that can find pictures but finds none, such as the one for two people above; the results are read anyway. |
| A search for folders finding the pictures of the folders it finds | The viewer would step through the pictures of the vacations, for a search by kind | It changes what such a search means for the pages of pictures (the grid and the list too), which is a matter of the search's language, not decided here. |

### Measurements

None were taken. The pages no longer ask the search about all the
pictures of a folder on every load; the viewer checks whether its
results, which it reads anyway, are empty. A search that finds no
pictures makes the viewer read the results of the search for
everything too, from the search cache, as a viewer without a search
does.

### Consequences

- From a folder reached from a search, the way to see its other
  pictures one by one is to leave the search, as for the steps of an
  image's page.
- A viewer or an image's page opened with a search that finds no
  pictures has that search only in its own address: its links have
  the search for everything. Leaving such a page doesn't lead back to
  the search; nor did it before, when the folder's links to the viewer
  and to the image's page dropped it.
- An image's page reached with a search that finds no pictures steps
  as the viewer does, on into the next folder, where the part above
  disabled both its buttons.

## The order of a search's pictures (2026-12-13)

The pictures that a search finds are in the order of the folders'
views: by their folder's day, then its name (`folderDayKey`), and
within a folder by time, as before. The viewer, an image's page, the
image grid and the list of pictures all go by it. This replaces "the
order is the viewer's, not the folder page's" of [The image page
within a search](#the-image-page-within-a-search-2026-12-13): the
viewer now has the folder page's order.

### Context

The parts above gave a folder's page one order, that of the folders'
views. The pictures of a search kept another one: their results were
keyed by the folder's name, then the picture's time. The viewer and
an image's page stepped from a folder to the next one by name, while
the folder's page, reached from the same picture, stepped to the next
one by day. The two orders agree only where every folder is named
after its date.

### Decision

The key of a picture among the results (`ResultKey`) is its folder's
key in the folders by day, then its own time key (`resultKey`); the
map of each folder's first picture is keyed by the folder's key too.
`buildImageMap` takes a folder's key once, and its pictures share it.
`imageNeighbours` is given the picture's folder, to find its key. The
list of pictures sorts its rows again in the browser, by folder first:
its folder column sorts by the folder's place in the results, not by
its name.

### Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| Keeping the order by name for the pictures | No change to the results | Two orders on pages one click apart, one of them that of no page that shows folders. |
| Sorting the pictures of the results on the pages that show them | The results stay as they are | Each page sorts on each load, and every page has to do it the same way; the map's key does it once, when the search runs. |

### Measurements

None were taken. The search does the same work; each folder's key is
taken once and shared by the keys of its pictures.

### Consequences

- The viewer and an image's page step to the next folder in the
  order of the folder's page. They can still reach other folders than
  it: they step among the folders with pictures that the search
  finds, the folder's page among the folders that it finds.
- A folder whose name doesn't start with its date now has its place
  by date in the image grid and the list of pictures, as in the
  folders' views.
