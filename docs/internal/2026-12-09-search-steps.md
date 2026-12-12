# Previous and next in a search

Date: 2026-12-09. Status: accepted.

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
