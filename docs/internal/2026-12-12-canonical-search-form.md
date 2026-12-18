# The canonical form of a search

Date: 2026-12-12. Status: accepted. The parser and the writer of the
stack notation that it names (`atomToParams`) were removed on
2026-12-18; the builders and the form stay, for the search language:
see [the search
language](2026-12-17-search-language.md#part-11-the-stack-notation-removed-2026-12-18).

## Context

A search is a tree of atoms: the terms (a year, a person), `Not`, and
the lists `All` and `Any` of other atoms. It is read from the
parameters of an address, and the pages write it back into every link
that keeps the search: the views of its results, the pages of the
grid, the viewer, the steps to the next year.

The same search can be written in many ways: a term can be in a list
twice, a list can have one term, and a list can be inside a list of
its kind (`a`, and all of `b` and `c`). The parser already read a
repeated term of a list once, and a list of one term as that term.
But a list inside a list of its kind was read as it was written, and
the links wrote that tree back, so the form of an address spread to
all the pages reached from it. Two things made it worse:

- The terms of a list were read in reverse. The parameters are read
  onto a stack, and `all` and `any` took their terms as the stack had
  them, the last one first. A link written from the search that was
  read had the terms in the other order than the address, and the
  next page flipped them back.
- What an address leaves uncombined is combined at the end, into one
  more `All` list. A term added after the list that an address ended
  in (as the pages wrote them) made a list of that list and the term,
  one level deeper for each term added.

Code that looks at the terms of a search had to undo this itself:
the steps of a search to the next year flatten the nested `All` lists
before they look for the year.

The search cache is keyed by the parameters that the search read is
written back as, so two forms of one search were two entries.

## Decision

A search read from an address is in **canonical form**, and the links
are written from it:

- a list directly inside a list of its kind is merged into it, in its
  place: all of `a` and (all of `b` and `c`) is all of `a`, `b` and
  `c`, and likewise for `any`;
- a term that is in a list twice counts once, at its first place (as
  before, and now also when a merged list brings it again);
- a list of one term is that term (as before);
- the search for everything (`ConstTrue`, written `all=0`) is left
  out of an `All` list, and the search for nothing (the `Any` of no
  terms, `any=0`) out of an `Any` list;
- a negation of a negation is the term itself (as before);
- the terms keep the order of their parameters.

Nothing else is rewritten. A list inside a list of the other kind, or
under a `Not`, stays as it is, and so does a term that decides the
result on its own (the search for everything among alternatives).

**The code.** There is no separate pass. The two functions that
build lists, `allAtom` and `anyAtom`, build them canonical: they take
the terms of the lists of their kind among their arguments
(`conjuncts`, `disjuncts`), drop the repeated ones, and give the term
itself for one term. The parser builds every list with them, from the
inside out, so what it gives is canonical at every level, and
`atomToParams` writes back what was read. The parser gives the two
builders the terms in the order of their parameters. The double
negation is removed by the parser's `not`, as it was; the builders
don't look under a `Not`.

Code that builds a search of several terms uses the builders (as the
steps of a search and the quick search do), not the `All` and `Any`
constructors, unless the terms are known to be two or more different
terms, none of them a list.

**The pages.** A page gets the search of its request from
`getAtomParams`, with the parameters for its own links: those that
the search read is written back as, not those of the request (and
none for a request without a search). So every page that keeps a
search in its links writes the canonical form, whatever address it
was reached by: the pages of a search, the page of a folder and the
page of an image.

## Alternatives

| Alternative | For it | Why not |
| --- | --- | --- |
| A function that rewrites a whole tree, run after parsing or before a link is written | One place that says what the form is; works on trees built anywhere | A second walk over the tree next to the builders, which already have to treat one term and no terms specially; every place that writes a link would have to remember to call it, where the builders cannot be forgotten by the parser. |
| Sorting the terms of a list | `a` and `b` would be one search with `b` and `a`, with one cache entry | The order is the one the reader chose, and the descriptions and the links would rearrange it. Atoms have no order of their own either. |
| More rules: everything among alternatives is everything, a term and its negation are nothing, and so on | Fewer forms still | Each is one more rule to know when reading an address next to its links, for searches that nobody writes. The rules chosen are the ones that the pages' own links ran into. |
| Redirecting an address that is not canonical to the one that is | The address bar would show the canonical form too | A redirect for each such request, to change what is shown for one page: every link of that page is canonical already. |

## Measurements

None. The builders do the same work per list as before, plus one
walk over the terms; a search has at most 50 parameters.

## Consequences

For someone using the application:

- The links of a search's pages have its terms in the order of the
  address, and no longer change form from page to page. A search
  entered in another form still works, and shows in the links in its
  canonical form.
- Searches that differ only in their form share their results in the
  search cache.

For development:

- A function over the terms of a search that was read can count on
  the form: the terms that all results meet are the search itself or
  the terms of its one `All` list. `conjuncts` still walks nested
  lists, for trees built by hand (as the tests do).
- A test that compares a search with one read back from its
  parameters compares with the canonical form.
