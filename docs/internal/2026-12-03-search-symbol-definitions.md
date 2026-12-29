# One definition per search symbol

Date: 2026-12-03. Status: accepted, in
[PR #151](https://github.com/iustin/corydalis/pull/151). The atom
built from a search parameter and the parameter of an atom
(`parseAtom`, `atomToParams`) were removed on 2026-12-18, with the
stack notation, and so was the description of an atom
(`atomDescription`), whose words for a missing value are now in the
definition: see [the search
language](2026-12-17-search-language.md#part-11-the-stack-notation-removed-2026-12-18).

## Context

A search is built from atoms, and each atom searches by one symbol:
the country, the year, the rating and so on, 38 of them. What a
symbol is was spread over a dozen functions (all in `Indexer`, but
for one in a handler), most of them with one equation per symbol:

- its name in search parameters (`symbolName`) and the way back
  (`parseSymbol`);
- its name in the path of the page listing its values, and the way
  back (the `PathPiece` instance);
- what its values are called, within a sentence
  (`atomTypeDescriptions`) and as a heading (`symbolPlCap`, in
  `Handler.Items`);
- whether a search by it can find pictures (`symbolFindsFiles`);
- how its atom is built from a search parameter (`parseAtom`) and from
  a quick search (`quickSearch`), and which atom matches a missing
  value (`buildMissingAtom`);
- in the other direction, the symbol of an atom (`atomSymbols`) and
  the search parameter of an atom (`atomToParams`).

A new symbol had to be added to each of these. Most are total
functions, so the compiler asked for the new equation, but not all:
`symbolFindsFiles` answered "yes" for any symbol it didn't list, and
the lookups by name answered "no such symbol" for a forgotten one.
The pairing of a symbol with the constructor of its atoms was written
out five times. And nothing showed a symbol as a whole: to see what
`TFlashSrc` is called, where it is listed and how its values are
read, one read five functions.

## Decision

Each symbol has one definition, a `SymbolDef` record given by
`symbolDef :: Symbol -> SymbolDef`. That function has one equation per
symbol, so the compiler still checks that no symbol is left out. The
record holds:

- `sdName` and `sdPathPiece`, the two names;
- `sdPlural` and `sdHeading`, the two captions;
- `sdFindsFiles`;
- `sdAtoms`, how the symbol's atoms are built from the text of a
  value: from a text operation (`TextAtoms`), from a comparison with a
  number (`NumberAtoms`, with the comparison's parser) or from one of
  a fixed set of values (`ChoiceAtoms`, with their parser);
- `sdMissing`, the atom for a missing value, if the symbol has one;
- `sdOrdered`, whether the symbol's values have an order of their own
  (as numbers do), which the list of its values keeps: the order in
  which `getAtoms` gives them.
- `sdNamedOnly`, whether the symbol is searched only when a search
  names it: a quick search word without a symbol doesn't try it. It
  is for a symbol that the folders keep no statistics of, whose search
  reads every picture (the physical focal length), and for one whose
  values a word would match by chance: the numbers other than the
  dates, as a bare `2018` would also be ISO 2000, its nearest third of
  a stop, and the fields with words of their own or with file names
  (problem, type, file name, status, folder class, flash), whose
  values are common words (2026-12-16).
- `sdAsFolders`, whether the symbol is about the folder as a whole
  (the place, the year, the folder, the event) and not about the
  single shot: a search by such symbols alone is shown as folders
  (2026-12-17, see
  [Folders or pictures](2026-12-17-folders-or-pictures.md)).
- `sdTechnical`, whether the symbol is about a technical detail of a
  picture, such as how the flash fired: the search box offers its name
  last, and the help page lists it in a table of its own (2026-12-29,
  see part 15 of
  [A search language written as text](2026-12-17-search-language.md)).

The functions above keep their names and types, and read their answer
from the definition. The lookups by name and by path piece go through
maps built from the definitions. `parseAtom` and `quickSearch` build
their atom with one function (`buildAtom`), and give it how the value
of a text symbol is read: as it is (or as a part, with `~`) for a
search parameter, always as a part for a quick search.

For the other direction, `atomParts` says what each atom is made of:
a symbol and a value, or other atoms and the search parameter that
combines them. It has one equation per atom and no catch-all;
`atomSymbols` and `atomToParams` are written in its terms and have no
equations per atom of their own. So the compiler asks for the
equation of a new atom, of either kind, as it did before in both
functions. That matters for `atomSymbols`, which the check of a
user's access reads: an atom it skipped would not be checked.

Whether a whole search can find pictures (`atomFindsFiles`) is read
from the definitions as well, through `atomParts`. It had a list of
its own, of the atoms that only folders match, with "yes" for any
other, and the two lists disagreed for one atom: a search by a generic
event was said to find pictures, which no picture can match. That
answer is now "no", the one change in behaviour here.

Not in the definition:

- how an atom is evaluated for a picture and for a folder
  (`imageSearchFunction`, `folderSearchFunction`), how it is described
  (`atomDescription`) and where the list of a symbol's values comes
  from (`getAtoms`). These are code, different for nearly every
  symbol, not attributes; each is a total function already, so the
  compiler asks for a new symbol's equation;
- the icon of a symbol (`atomIcon`, in `Handler.Utils`), which is a
  style sheet class and belongs with the pages;
- who may search by a symbol (`getSymbolAccess`), which depends on the
  user.

## Alternatives

**A list or a map of definitions**, instead of a function. Rejected:
the compiler wouldn't notice a symbol without a definition.

**One line per symbol**, through a helper for each kind of symbol
taking the texts in order. Rejected: four texts in a row, some of
them equal for one symbol and different for the next (`"title"`,
`"title"`, `"image titles"`, `"Image titles"`), are easy to swap
unnoticed. The record names each, at the price of nine lines per
symbol.

**Deriving the atom for a missing value** from the way the symbol's
atoms are built (a text operation has `OpMissing`, a comparison has
`OpNa`), with a flag for the symbols that always have a value.
Rejected: the symbols with a fixed set of values have an "unknown"
value of their own, or none, so they would need a second mechanism.
The atom is stated instead, and a test checks, for every symbol, that
it is an atom of that symbol.

**Moving the evaluation and the description of atoms into the
definition** too. Rejected: it would move code without making it
simpler, into a record of function fields, and split functions that
now read well as a whole (e.g. all the ways a folder is matched).

**Making the symbol part of the atom's type**, an atom being a symbol
indexed by the type of its values, together with a value. This would
remove the pairing of symbols and constructors altogether, and with
it most of `atomParts`. Not done: it changes every place that builds
or matches an atom, in the code and in the tests, and needs wrappers
to list the symbols and hand-written `Show` and `Eq` instances. The
definitions don't stand in its way.

## Measurements

None for speed: each changed function is a match on a constructor
and the read of a field, or a lookup in a map of 38 entries, and runs
a few times per request or per listed value.

That nothing else changed was checked beyond the tests, with a
program written for this and not kept. It printed, for every symbol,
the results of all the functions above, with 57 values each (valid
and invalid, for every kind of symbol) as a search parameter and as a
quick search, and for the atoms built, their symbols, their
parameters and the parameters read back. Its output (2313 lines) was
the same before the change and after each of its commits, but for
the answer on generic events in the last one. What stays is in
`IndexerSpec`: tests that each symbol is found by its name and its
path piece, that the atoms built for a symbol are atoms of that
symbol, that the atom of a missing value is written as the symbol's
`no-` parameter, and that an atom and its symbol agree on finding
pictures.

## Consequences

- A new symbol needs a constructor in `Symbol` and in `Atom`, a
  definition, an equation in `atomParts`, its icon, and its equations
  in the functions that evaluate, describe and list it. The compiler
  points at each of them.
- The definition is where further attributes of a symbol go (e.g.
  other names it could be searched by).
- The code isn't shorter: the definitions take about as many lines as
  the equations they replace.
- `symbolPlCap` is exported by `Indexer`, no longer by
  `Handler.Items`.
