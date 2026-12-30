# A search language written as text

Date: 2026-12-17. Status: accepted; built in steps, of which this
record has a part for each:

1. [The text and its parser](#part-1-the-text-and-its-parser-2026-12-17)
2. [The printer](#part-2-the-printer-2026-12-17)
3. [The fields](#part-3-the-fields-2026-12-17)
4. [The atoms back to text](#part-4-the-atoms-back-to-text-2026-12-17)
5. [The plain word](#part-5-the-plain-word-2026-12-17)
6. [The text in an address](#part-6-the-text-in-an-address-2026-12-17)
7. [The search box](#part-7-the-search-box-2026-12-18)
8. [The quick search removed](#part-8-the-quick-search-removed-2026-12-18)
9. [A search shown, corrected and explained](#part-9-a-search-shown-corrected-and-explained-2026-12-18)
10. [The links in the language](#part-10-the-links-in-the-language-2026-12-18)
11. [The stack notation removed](#part-11-the-stack-notation-removed-2026-12-18)
12. [The date field](#part-12-the-date-field-2026-12-23)
13. [The days of every year](#part-13-the-days-of-every-year-2026-12-23)
14. [Text without the accents on its letters](#part-14-text-without-the-accents-on-its-letters-2026-12-23)
15. [Technical fields](#part-15-technical-fields-2026-12-29)
16. [The shape of a picture](#part-16-the-shape-of-a-picture-2026-12-29)
17. [The aspect ratio of a picture](#part-17-the-aspect-ratio-of-a-picture-2026-12-29)
18. [The role of an image with composite images](#part-18-the-role-of-an-image-with-composite-images-2026-12-29)

## Context

A search is a tree of atoms (see [One definition per search
symbol](2026-12-03-search-symbol-definitions.md)): a term for each
symbol, joined by "all of", "any of" and "not". The tree can say a lot,
but a person has only two ways to write one:

- The address of a search page, which lists the atoms in the order of
  a stack machine: `country=Italy&country=France&any=2&year=2018&all=2`
  (see [The canonical form of a
  search](2026-12-12-canonical-search-form.md)). The manual describes
  it, and it can be typed, but the operators come after their terms,
  and no page offers a place to write it: a search is refined by
  editing the address.
- The quick search of the navigation bar and of the home page, which
  takes words. Each word is tried on many symbols, and the ones that
  find something are kept. A word can name its symbol
  (`country:italy`), and a number can be compared or be a range
  (`iso:>=3200`, `year:2015..2018`). But it has no "or", no "not" and
  no grouping: the same symbol twice means both (so two countries find
  nothing), quotes and parentheses are searched as text, a symbol's
  name with a typing mistake silently becomes a text search, and what
  a word means depends on what the library holds.

So most of what the tree can say can only be written in the address, a
search made of words can't be refined where it was typed, and a search
that finds nothing doesn't say why.

## Decision

One text language that is the written form of the atom tree, in both
directions: a parser reads a text into a tree, and a printer writes
every tree as one text. The search box takes it, the pages show the
search in it, and the address carries it as one parameter. The atoms,
and how they are matched against pictures and folders, stay as they
are.

The language, in short:

- Terms side by side must all hold; `and` between them changes
  nothing.
- `or` joins alternatives, and binds tighter than side by side:
  `italy or france 2018` is `(italy or france) 2018`.
- `-` directly in front of a term, or `not`, negates it. Parentheses
  group.
- `field:value` restricts a term to a field. `=`, `!=`, `<`, `<=`,
  `>`, `>=` follow the field's name directly (`iso>=3200`), or a colon
  (`iso:>=3200`).
- `a..b` is a range, of which one end may be left out; a comma
  separates the values of one field, any of which may match (after
  `!=`, none of them may).
- What is inside double quotes is always text: no operator, field,
  comma or range. A quoted word or value means the same as the bare
  one.

It is built in small steps, each a change of its own, with nothing
visible before the pages take the text: the parser, the printer, the
step from what was written to atoms (the fields, their values, the
messages), the atoms back to text, the plain word, the pages that take
the text, the switch of the search box, and the removal of the old
quick search and of the stack notation. With the last step, addresses
in the stack notation stop working: they are not carried over.

## Alternatives

**Extending the quick search** with `or` and `-`. Rejected: its
meaning depends on the library (a word is whatever it matches), so a
search couldn't be printed back, and links couldn't be written in it.

**A library for an existing query language** (the syntax of a search
engine or of a mail client). Rejected: the generic part (terms, `or`,
negation, parentheses) is the small part; the fields, their values and
units, and the messages are ours either way, and a foreign grammar
brings rules (wildcards, boosts, required terms) that mean nothing
here.

**An external search engine, or a query language like SQL.** Rejected:
the first replaces the atoms, which work, to gain a syntax; the second
is longer to type than the address it replaces.

**`or` binding looser than side by side**, as in programming
languages: `italy or france 2018` would be "Italy, or France in 2018".
Rejected: a search is mostly a list of terms that narrow each other,
with now and then a choice of values for one of them. With the tighter
`or`, adding a term always narrows, and the choice needs no
parentheses.

**Reading addresses in the stack notation for ever**, next to the
text. Rejected: two written forms of one tree, of which one is used
by nobody once the pages write the other.

## Measurements

None: the decision rests on what the two written forms can and can't
say, not on numbers. The parts say what was measured for each step.

## Consequences

- Little changes for users until the switch of the search box. The
  steps up to the plain word add code that no page calls; from the
  step that takes the text in an address
  ([part 6](#part-6-the-text-in-an-address-2026-12-17)), a search
  can be typed into an address.
- After the last step a search has one written form, in the search
  box, on the pages and in the address, and bookmarks of searches in
  the stack notation no longer open.
- The fields, their names and the messages become part of what users
  type, so renaming a symbol becomes a visible change.

## Part 1: the text and its parser (2026-12-17)

### Context

The first step, with nothing above it yet: no code reads a search
from one text. The quick search splits its text at white space and
each word at its first colon, and the address is read parameter by
parameter.

### Decision

`SearchLanguage.Parser` reads a text into a tree of what was written
(`Term`): the terms and how they are joined, and for a term on a
field, the name, the comparison and the values, all still text. It
doesn't know which fields exist, nor anything of the library; that is
the next steps', which can then say "there is no field named contry"
with the whole search at hand. What a plain word searches, and what a
colon alone compares, are theirs to say as well: the tree only keeps
that a word, or a colon, was written.

The grammar is in the module's header. Its choices:

- **Lenient where nothing is lost**: a phrase that is never closed
  runs to the end, a backslash at the very end is a backslash, and
  the comparisons are also read in the other spellings of today's
  addresses (`/=`, `≠`, `≤`, `≥`). A person typing in a search box is
  helped more by a result than by a message about a quote.
- **Strict where the text has no one reading**: `spain or`, `()`,
  `country:italy,`. Dropping the operator would give a result, but
  not that of the search the person was writing. The same goes for
  text directly after a field's values (`year:2015..2018..2020`,
  `country:(italy or france)`, `city:"new"york`): read as a term of
  its own, it would search for something the person didn't ask for.
- **A field without values is read, not refused** (`country:`): the
  next step knows the field, and can say what to write instead.
- **The field's name is lowered, the values are not**: names are
  compared as written by us, values are the next step's to read. The
  name is lowered letter by letter, so that it is still a name and
  reads as itself (the lower case of a whole text can have other
  characters: that of `İ` is an `i` and a combining dot).

Every text is either a search or has one of a few named mistakes
(`Mistake`): an operator without its terms, a comma without its
values, a range without ends, text directly after a field's values,
parentheses that don't match or hold nothing. Each has a sentence of
its own (`mistakeText`). Where the grammar can't go on, the parser
fails with the mistake that this is (`orMistake`, megaparsec's
`customFailure`).

One rule keeps those mistakes from being hidden. Of two failures,
megaparsec reports the one further on in the text, and a mistake of
ours wins over an error of its own only at the same place. So a
parser given to `orMistake` has to fail where it starts, without
having read further: a value's single dot is checked by looking ahead
before the dot is taken, not by taking it and looking after it. The
two parsers that do fail further on and go back (`try`: the minus,
which looks at the character after it, and the words `and`, `or` and
`not`, which look at what ends them) are safe, because the same text
is then read as a word, which goes at least as far.

### Alternatives

**A hand-written parser** without a library. Rejected: megaparsec was
already built, as a dependency of the database library, and the
grammar reads closer to its description with it.

**A separate tokenizer.** Rejected: what a comma or two dots mean
depends on where they are (in a field's values, or in a plain word),
which a grammar over the text says more simply than a list of tokens.

**The parser's own error reports**, shortened. Rejected: they name
what the grammar expected ("unexpected end of input, expecting white
space or word"), not what the person did.

**Positions in the tree and in the mistakes**, to underline the place
in the search box. Left out until a page needs them: a search is one
line, and a mistake names its operator.

**Reading text directly after a field's values as the next term**, as
a word directly after a closing parenthesis is. Rejected, see
"strict" above.

### Measurements

A property checks that every text is a search or one of the named
mistakes, on texts made of the pieces of the language (operators,
signs, dots, commas, quotes, parentheses) and of arbitrary text
(`genSearchText` in `test/SearchLanguage/WrittenSearches.hs`). It
runs on 20,000 texts in the test suite; for one run (this change, GHC
9.10.3) the count was raised to 600,000, and no text gave another
error.

The rule about failing where the parser starts came from that
property: with the single dot taken first, `or>=....` gave megaparsec's
own error, and the property found it after about 17,000 texts. The
generator had no piece of several dots then (it has one now), so the
text was found late; a piece that the generator doesn't make is a
part of the grammar that the property doesn't check.

### Consequences

- Nothing changes for users yet: no page calls the parser.
- megaparsec is a direct dependency; the build has no new package.
- The next steps build on `Term`: the printer writes it, and the step
  to atoms reads it. A change of the grammar is a change in one
  module, of its header and of this record.
- A new way for the grammar to fail must fail with a `Mistake`, and
  new syntax must add its pieces to the generators of the tests; the
  property can only fail for texts that it makes.

## Part 2: the printer (2026-12-17)

### Context

The other direction of part 1: the pages will show a search in the
language and write their links in it, so a tree needs a text. A tree
has many: `not beach` and `-beach`, `iso:>=3200` and `iso>=3200`,
`"spain"` and `spain`, any number of spaces and parentheses.

### Decision

`SearchLanguage.Printer` writes a tree of what was written (`Term`)
as one text, which reads back as that tree. Of the texts of a tree it
writes always the same one, and a short one: one space between terms
and no `and`, `or` in lower case, a minus for a negation, the sign of
a comparison directly after the name, parentheses only where the tree
has a list inside another term, and quotes only where they are needed.

Whether a word or a value needs quotes is asked of the parser: it is
written bare if that reads back as itself. The grammar's rules for
what a plain word is (no operator, no negation, no term on a field,
no white space or parentheses) are thus in one place. A value is
tried where the most can go wrong, as the low end of a range after a
colon: a sign first would be read with the field's comparison, and a
dot last with the two dots of the range. So some values get quotes
that they would not need where they stand (`title="=3"`); one rule
for all places is worth more than those few quotes.

The printer keeps the tree as it is: it doesn't merge a list into the
list around it, drop a double negation or order the terms. Those are
changes of the search, which belong to the atoms (see [The canonical
form of a search](2026-12-12-canonical-search-form.md)); here, two
trees as the parser gives them that differ have texts that differ.

The parser never gives a list of one term, nor an empty list inside a
search, and such trees have no text that reads back as them. The
printer still writes something for each: a list of one term reads
back as the term, and an empty list is written as `()`, which reads
back as the mistake of empty parentheses, not as a search that finds
everything.

### Alternatives

**Rules of its own for the quotes** (a list of the characters and
words that need them). Rejected: a second copy of the grammar, which
would be wrong the first time the grammar changes, and wrong in a way
that only shows for rare words.

**Always quoting** words and values. Rejected: `country:"italy"
"2018"` is not what a person would write, and the pages show this
text.

**Lists that can't be empty or of one term in the type** (`Term`
with non-empty lists of two). Rejected for now: it makes every use of
the tree heavier to rule out two cases that only the step from atoms
could produce, and that step will have to build its lists from
atoms that are in canonical form already.

**Keeping how the person wrote it** (their `not`, their spaces), by
recording it in the tree. Rejected: the links of the pages are
written from atoms, which have no such record, and one text for one
tree is what makes two links to the same search equal.

### Measurements

Three properties check that what is written reads back as the same
tree: for trees made directly, with any text as words and values
(`genTree` in `test/SearchLanguage/PrinterSpec.hs`), for the trees
that the parser gives for the texts of part 1's generator, and for
those of every form of the grammar. They run on the usual 100 cases
each in the test suite; for one run (this change, GHC 9.10.3) the
count was raised to 20,000 each, with no failure. A fourth property
checks the quotes: the text written for a search of the grammar's
generator has no more of them than the text that was read.

The first of these runs found nothing, and a review then found a tree
of the parser that didn't read back: the name of a field with a
letter whose lower case, taken of the whole text, is no letter (see
part 1). The generators made names from a few letters only; they now
take any.

### Consequences

- Nothing changes for users yet: no page calls the printer.
- A change of the grammar that makes a bare word mean something else
  changes what the printer quotes with no change here; the properties
  check that it still reads back.
- The steps that follow can compare searches by their text: two trees
  as the parser gives them have the same text only if they are the
  same tree.

## Part 3: the fields (2026-12-17)

### Context

The tree of part 1 holds what was written: for a term on a field, a
name, a comparison and values, all text. The atoms are built from a
symbol and one text, in which the value carries its comparison
(`>=3200`, `~ita`, `2015..2018`): that is how an address in the stack
notation writes them, and `numParser` and `parseString` read them.
Each symbol says how its atoms are built (`AtomBuilder`): from a text
operation, from a comparison with a number that its own parser reads,
or from one of a fixed set of values.

### Decision

`SearchLanguage.Fields.termAtom` gives the atom that a tree means, in
canonical form, or the first misuse of the fields in it (`Misuse`).
It needs no library: a search means the same whatever the library
holds.

**Every symbol is a field**, under its name, and the kind of a field
is what its symbol already says with its builder. So a new symbol is
a field without a change here.

| Field | `:` | `=` | `!=` | `<` `<=` `>` `>=` | `a..b` |
|-------|-----|-----|------|-------------------|--------|
| Text (`country`, `person`, `title`) | holds the text, in any case | is the text, capital letters included | not `=` | refused | refused |
| Number (`year`, `iso`, `rating`) | equal | equal | has another number | compared | both ends included |
| Fixed values (`month`, `type`, `kind`) | is the value | is the value | not `=` | refused | refused |

The choices in it:

- **A colon is the lenient comparison of the field, an equals sign the
  exact one.** For text, both exist as atoms (`OpFuzzy`, `OpEqual`),
  and the exact one compares the capital letters as well, because that
  is what the atom does and what the links of the pages ask for. An
  equality that ignores the case would be a new atom, not a new
  spelling. For the other fields the two signs mean the same.
- **`!=` is what the atoms have.** A number field has an atom for it
  (`OpNe`), which finds the pictures with another number, and not
  those without one. The other fields have none, so their `!=` is the
  negation of `=`, which also finds what has no value. Reading
  `iso!=100` as the negation of `iso=100` would leave `OpNe` without
  a text.
- **Of several values, any one may match; after `!=`, none of them
  may.** With "any" after `!=`, `year!=2015,2016` would find every
  picture that has a year.
- **A range follows a colon or an equals sign**, its ends in either
  order (as `numRange` takes them), and a range with one end is the
  comparison with that end (`iso:3200..` is `iso>=3200`). After
  another sign it is refused: `year>2015..2018` could be read in more
  than one way, and no atom finds the numbers outside of a range
  (`year!=2015..2018`).
- **A value is read by the symbol's own parser**, so a number can be
  written in every form that the stack notation reads: `f-stop:f/2.8`,
  `shutter-speed<1/1000`, `focal-length:24mm`. All of the value is
  the value: a sign or two dots inside it (which only quotes, or a
  second sign, can put there) are not read again, as that notation
  would.
- **The fixed values are read in any case** (`type:Movie`), as the
  names of the fields are. Some of the symbols' parsers do so and
  some don't; here the value is lowered for all of them.
- **What the field can't do is refused, not read as something near
  it**: a comparison or a range on a field without numbers, a value
  that the field can't have, no value at all, a field that doesn't
  exist. A text is not compared by the alphabet, and a range on a
  text field is not read back as a text with two dots (a value with
  two dots goes in quotes, where all is text). Each misuse has a
  sentence of its own (`misuseText`), which names the field by the
  name that was written, not by the symbol's own.
- **Three fields are no symbols**: `has:` and `no:` take the name of
  a field, and find what has a value of it and what has none
  (`has:person`, `no:country`); `is:` takes a word that is the value
  of a field with fixed values, without the field (`is:movie` is
  `type:movie`). The words are the types but the unknown one, the
  statuses, the kinds of events with their categories, and `weekday`
  and `weekend`. All three are built as fields with fixed values, so
  their signs, their lists of values and their misuses are those of
  any such field: `is!=movie`, and `no:country,city` for what is
  without a country or without a city. `has:` and `no:` take the
  fields whose symbol has an atom for a missing value. A field that
  nothing is without (`folder`) has none, and neither has `kind`:
  a folder without an event is found by `no:event`. Such a name is
  refused with the sentence of any value that a field can't have; a
  sentence of its own is left for when a page shows them.
- **Some fields have other names**: the word that a person may think
  of first (`people` for `person`, `tag` for `keyword`, `aperture`
  for `f-stop`), and short ones for long names (`kw`, `mp`,
  `shutter`). They are one short list in the module (`otherNames`),
  each with its symbol; where two symbols would fit, the list says
  which one it is (`flash` is `flash-source`). The names are read
  wherever the name of a field is, also after `has:` and `no:`, and
  suggested for a misspelt name as the symbols' own names are. The
  list is short on purpose: every name in it is one that a symbol
  added later can't have.
- **A name that is no field's gets the fields that it is near**
  (`did you mean "country"?`): those with the fewest slips of typing
  between them and the name. A slip is one character added, dropped
  or replaced (`Utils.EditDistance`). A name that is a field with two
  neighbours swapped, and nothing else, is one slip from it as well
  (`coutnry`); next to another slip, the swap counts as the two
  replacements that it is. Near is fewer slips than half of the
  name's characters, and two at most: one slip in a name of three or
  four characters, two from five on, and none in a shorter name,
  which is one slip from too many fields.
- **A plain word is refused**, until the step that says what a plain
  word searches; the tree keeps that a word was written.

The first misuse is the one returned. The terms are looked at in
their order; in a term, the name comes first, then whether a value is
missing, then the values in their order, and for one value a range
that the field doesn't take, then the sign, then the value itself.

The lists and the negations are built with the functions that build
the canonical form (`allAtom`, `anyAtom`, and `notAtom`, which the
reader of the stack notation uses as well), so `--country:italy`
means what `country:italy` means, and a term written twice counts
once.

`Misuse` is a type of its own, next to the `Mistake` of part 1: a
mistake is in the text, whatever the fields are, and a misuse is in
what a readable text asks of the fields. A page shows the one or the
other.

Two readers of numbers that the symbols share were made stricter for
this, as the language puts typed text in front of them: a whole
number that its type can't hold was read as another number (2^64 + 5
as 5), and a real number too large for its type as an infinity. Both
are refused now, in the stack notation as well.

### Alternatives

**Giving the sign and the value back to `buildAtom` as one text**
(`">=" <> value`), to reuse `numParser`. Rejected: it reads again
what the tree already holds apart, and a value that begins with a
sign (a quoted `"<3"`) would be read as a comparison.

**A field of its own in each symbol's definition** for the
comparisons that it takes. Rejected: the builder says it already, and
a second statement of the same could disagree with it.

**Dropping a term that can't be read, or searching it as text**, as
the quick search does with a name that is no symbol's. Rejected: the
result would be that of another search than the one written, with
nothing to say so (see the context of the record).

**`!=` as the negation of `=` for every field.** Rejected, see the
choices above.

**The other names in each symbol's definition**, next to its name.
Rejected for now: only the language reads them, and a field in the
definition of every symbol, empty for most, is more to read than one
short list. They can move there when a page (the help, the completion
of what is typed) needs the names by symbol.

**A value that stands for "none" in every field** (`country:none`,
`country:*`), instead of `has:` and `no:`. Rejected: that text could
then not be searched for in a text field, unless quotes changed what
a value means, and a quoted value means the same as the bare one;
"none" is also a value of its own for the flash.

**A library for the distance between two texts.** Rejected: it is
one short function, and the build would get a package for it.

**The distance that counts two swapped neighbours as one change
itself** (Damerau's), which would also find a swap next to another
slip. Rejected: its rows need the row before the last one as well,
for a case that is rare; the swaps of a field are a short list to
look the name up in.

### Measurements

A property compares the atom of a term on a field with the atom that
the stack notation gives for the same field, comparison and value,
for every field and every comparison that both have, with values that
the field reads (from a list in the tests), values of other fields
and arbitrary text; a second one does the same for ranges. Both leave
out the values that the two notations read differently on purpose
(those that begin with a sign of the stack notation, or hold two
dots), which have properties of their own. They run on the usual 100
cases each in the test suite; for one run (this change, GHC 9.10.3)
the count was raised to 20,000 each, with no difference.

### Consequences

- No page calls this yet. One thing changes for users, in the stack
  notation: an address with a number that its type can't hold is
  refused, where it found the pictures of another number.
- No symbol can be named `has`, `no` or `is`, and the keyword of a
  new kind of event is a word of `is:` at once; the tests check both,
  the second by comparing every word with its field, which fails for
  a keyword that another of those fields has as well.
- No symbol can have one of the other names (a test checks it). An
  atom has no memory of the name that was written, so the step that
  writes atoms back as text will write the symbol's own.
- A new symbol needs values in the list of the tests (a test fails
  until it has two), so that the properties try it with values that
  it reads.
- When the stack notation is removed, the properties that compare
  with it go, and the tests need another way to tell which values a
  field reads (`readsValue` asks that notation's reader); the other
  examples stay.

## Part 4: the atoms back to text (2026-12-17)

### Context

Part 3 reads a text into atoms. The pages will also have to show a
search as text, and to write their links in it, so every atom needs a
text that means it.

An atom was written in one way only, as the search parameters of an
address, by a class with an instance for each type of value
(`OpParam`), which went from the value straight to that notation
(`~ita`, `>=3200`, `no-country`). And some atoms had no text in the
language at all: the search for everything where it is a term among
others, the search for nothing, and a text field's atoms for the
empty text.

### Decision

`SearchLanguage.Fields.atomTerm` gives the tree of a text that means
an atom, and the printer of part 2 writes it. A search in canonical
form reads back as itself, and any other one as its canonical form.

A search has many texts; the tree is of one of them, always the
same:

| Atom | Text |
|------|------|
| A text field's whole value | `country=Italy` |
| A text field's values that hold a text | `country:ita` |
| A number, or a fixed value | `year:2018`, `type:movie` |
| A comparison of numbers | `year!=2018`, `iso>=3200`, `year:2015..2018` |
| No value of the field | `no:country` |
| The negation of that | `has:country` |
| The negation of a whole value, on a field without numbers | `country!=Italy`, `type!=movie` |
| Any other negation | `-year:2018`, `-(year:2018 type:movie)` |
| Everything | the empty text; `is:anything` among other terms |
| Nothing | `is:nothing` |

The choices in it:

- **A field is written under its symbol's name**, and where two
  signs mean the same, with the colon. The atom doesn't know which
  name or sign was typed (part 3).
- **A negation is written as a person would write it** where the
  language has a text for it: `has:country`, and not `-no:country`;
  `country!=Italy`, and not `-country=Italy`. These are the texts
  that part 3 reads as those atoms. A number field's `!=` is an atom
  of its own, so the negation of its `=` keeps the minus.
- **The unknown type is written as a value of its field**
  (`type:unknown`, `type!=unknown`), though `no:type` and `has:type`
  read as the same atoms: it is one of the type's values, under that
  name, in the stack notation and in the manual as well.
- **Several values of one field are not gathered after one name.**
  `country=Italy,France` is read as two alternatives, and written
  back as `country=Italy or country=France`. Gathering them is left
  for when the pages show the text.
- **`is:` takes two more words**, `anything` and `nothing`, for the
  search that finds everything and the one that finds nothing. The
  first is the empty text, which can't be a term among others (empty
  parentheses are a mistake of part 1, kept as one: typed, they are
  a slip more often than a wish for everything); the second had no
  text. Both are terms of searches in canonical form: the negation
  of everything (`Not ConstTrue`), and an `Any []` among terms that
  must all match.
- **An empty text in quotes is a value of a text field**
  (`country=""`, `country:""`). Part 3 refused it as a missing
  value, as it refuses a field with nothing after its sign. The
  atoms for it exist, and the stack notation writes and reads them.
  Nothing after the sign is still a missing value, and so is an
  empty text on the other fields and at the end of a range. A quoted
  value still means what the bare one means: nothing after the sign
  is no value, not a bare empty one.
- **The fixed values are read in the case of the text fields**, by
  folding the text where part 3 lowered it. The two differ for a few
  letters only, and the plain word of the next part needs both kinds
  of fields to agree on which texts are one word.
- **Every atom has a tree**, also the few that no text means, whose
  text is then refused when it is read: the atom for a missing value
  of a field that nothing is without (`no:folder`), and one for a
  value that the field's reader doesn't give (the 32nd day of a
  month). No reader builds these, and no page does.

In `Indexer`, an atom now says how it searches for its value apart
from any notation (`ValueSearch`: the value itself, a text that holds
it, a number below it, no value, and so on; one instance of
`AtomValue` per type of value, where `OpParam` was). The stack
notation is written from that by one function (`searchParam`), and
the language by another (`valueTerm`). What an atom is made of
(`AtomParts`) names the three ways in which an atom combines others,
where it had their search parameter, so both writers say what they
do with each and the compiler asks for a new one.

### Alternatives

**Writing the text from the search parameters of the stack
notation**, by reading the sign in front of the value again.
Rejected: it reads again what the atom holds apart, and a value that
begins with one of those signs would be read as a comparison (the
same reason as for reading, in part 3).

**A second class next to `OpParam`**, with an instance per type of
value for the language. Rejected: two statements for each type of
what its values mean, which could disagree; with `ValueSearch` each
type says it once.

**A writer that gives no tree for the atoms that no text means.**
Rejected: every caller would handle a case that doesn't come up, and
the text that is written for them says what the atom is, which helps
if one ever shows up.

**A minus for every negation.** It reads back as the same atom, and
is less code. Rejected: `-no:country` is not what a person writes or
expects to see for a search typed as `has:country`.

**Reading empty parentheses as the search for everything**, instead
of a word for it. Rejected: see the choices above.

### Measurements

Properties check that the text of a search reads back as its
canonical form (and as the search itself if it is canonical), for
searches of atoms of every symbol joined in any way, with any text as
the value of a text field; that a search read from any text that
means something is written as one text, which reads back as the same
search; and that the text means what the address of the search in the
stack notation means. The last one leaves out the texts that begin
with a tilde, which that notation reads as its sign, and the searches
of more than its 50 parameters. They run on the usual 100 cases each
in the test suite; for one run (this change, GHC 9.10.3) the count
was raised to 30,000 each, with no failure.

### Consequences

- No page calls this yet.
- A new symbol is written without a change here, as it is read.
- No type, status or kind of event can have the keyword `anything`
  or `nothing`: `is:` tries those fields first, and a test fails
  when the two words mean something else.
- When the stack notation is removed, `searchParam` goes with it, and
  the property that compares with it; `ValueSearch` stays, for the
  language.

## Part 5: the plain word (2026-12-17)

### Context

Most searches are typed as words, without a field: `beach`, `2018`,
`ann`. The quick search tries a word on every symbol that a search
doesn't have to name (`sdNamedOnly`, see [One definition per search
symbol](2026-12-03-search-symbol-definitions.md)), and keeps the ones
that find something in the library. Part 3 refused a plain word, and
the tree of part 1 keeps that one was written.

### Decision

A plain word, or a phrase in quotes, is searched in every field that
a search doesn't have to name, as the word after a colon would be in
that field, and any one of them may match. Today these are `country`,
`province`, `city`, `location`, `person`, `keyword`, `title`,
`caption`, `year`, `season`, `month`, `day`, `camera`, `lens`,
`folder`, `event` and `kind`.

The choices in it:

- **As after a colon.** A text field finds the values that contain
  the word, in any case, and every word is a text. The other fields
  take part if they read the word: a year reads a number, and a
  season, a month, a day or a kind of event one of its values. So
  `june` is the month and also a title with "june" in it, and `2018`
  is the year and also a folder with 2018 in its name. A comparison
  or a range needs a named field: as words, `>2018` and `2015..2018`
  are searched as texts.
- **The library is not asked.** The quick search keeps the fields
  that find something, so what a word means there depends on what
  the library holds. Here a word means the same everywhere, which is
  what lets a search be written back as text, a link be written in
  the language, and a page say what was searched when nothing is
  found.
- **A word is written back as a word.** What a word means is a
  list of alternatives, and the writer of part 4 would write a term
  on each field. So where alternatives are all that a word may mean,
  in that order, it writes the word instead, also among other
  alternatives (`beach or year:2018`). The word is written in the
  case that the fields compare in (`Beach` comes back as `beach`),
  since that is the text that the atoms have. Some of a word's
  alternatives, or all of them in another order, are written as terms
  on their fields: as the word, they would read back as another
  search.
- **A phrase is a word**, as in part 1: `"new york"` is searched as
  one text, and `"country:italy"` as that text, not as a term on the
  field. The empty phrase (`""`) is a word as any other: every text
  contains it, so it finds what has a value in one of the text
  fields.

`termAtom` now has an atom for every tree whose fields are used as
they can be; the misuse for a word without a field is gone.

### Alternatives

**Keeping only the fields that find something**, as the quick search
does. Rejected: see the choices above. A page can still say which of
a word's fields found something, without the search meaning less.

**An atom of its own for a word.** Rejected: the atoms, and how they
are matched, stay as they are (the decision of this record), and the
list of alternatives says the same; only the writer has to know what
a word looks like.

**Recognising a word's alternatives in any order, or among others
that lie between them.** Rejected: the canonical form keeps the order
of the terms, so the word would read back as another search than the
one that was written.

**Another list of fields for the language than the quick search
has.** Rejected for now: one statement per symbol of whether a search
has to name it serves both, and the two would otherwise find
different pictures for the same word until the quick search is
removed.

### Measurements

Properties check that a word means the alternatives of the fields of
a list in the tests, each as after a colon, for any text; that what
a word means is written as that word in the case of the fields; and
that some of its alternatives, or all of them in another order, are
written without a word. The properties of part 4 now have words
among their searches as well, so they check that a word among other
terms reads back as the same search. They run on the usual 100 cases
each in the test suite; for one run (this change, GHC 9.10.3) the
count was raised to 30,000 each, with no failure.

Not measured: what a search of words costs. A word is tried on 17
fields, of which the 12 text fields always read it, so it is 12
alternatives or more, each tried on a picture until one matches. The
quick search keeps the few that find something, after trying each on
the whole library once. That is for the step that gives the language
a page, which is the first to run such a search.

### Consequences

- No page calls this yet; the quick search is as it was.
- A search with a plain word is shown as pictures (see [Folders or
  pictures](2026-12-17-folders-or-pictures.md)): some of a word's
  fields are about the single shot. The quick search drops the fields
  that find nothing before its page chooses, so today a word that
  only a year or a country matches opens the folders. The step that
  gives the language a page has to say how its page chooses.
- A symbol that a search doesn't have to name joins the fields of a
  word; a test has their list, and fails until the symbol is in it.
- The stack notation takes 50 search parameters at most, and a word
  is 13 or more (its alternatives, and the one that joins them): an
  address in that notation holds a search of three words, and not
  one of four (a test has both). The text of the language has no
  such limit, so the pages of a search of words have to carry the
  text.

## Part 6: the text in an address (2026-12-17)

### Context

Parts 1 to 5 are three modules, each with the functions of its own
step: the parser reads a text into the tree of what was written, the
fields say which atoms that tree means and which tree an atom has,
and the printer writes a tree. Nothing joined them, so nothing in the
application could take a text and run it.

The pages that take a search (the views of the pictures and of the
folders, the pages of a folder and of a picture, the viewer, and
`/search`, which leads to one of them) read it from the parameters of
their address in the stack notation, where every parameter is a part
of the search, and write it in their own links in the same way.

Nothing limited a search read from a text either. An address in the
stack notation is refused past 50 search parameters, as a search is
run on every picture and folder, and the quick search past ten words.
The text had no such limit.

### Decision

**One function each way.** `SearchLanguage.readSearch` gives the
search that a text means, or a sentence for the person who wrote the
text: that of the mistake in it (part 1), or that of the misuse of a
field (part 3). `writeSearch` gives the text of a search (parts 4 and
2). The rest of the application uses these two.

**A search has 200 atoms at most.** They are counted on the search
that was read, and all of them count: its terms, and the atoms that
join or negate them. A term on a field is one atom for each of its
values, and a plain word one for each field that it is searched in,
which is 12 to 15, and one that joins them (part 5). So a search takes
twelve plain words, whichever they are, and fifteen of most; or the
ten of the quick search with room for terms on fields; or 199 values
of one field. A search with more is refused, with a sentence that
names the limit and says how a word counts. The atoms that are on no
field count as well (`is:anything`, `is:nothing`, and what joins
them): a text of those alone, nested, would otherwise be a search of
any size.

**The cache of the searches keeps a search by its atoms**, as they
are shown, where it kept it by its address in the stack notation.
That notation writes two searches alike: the whole value `~ita` of a
text field, and the values that contain `ita`. No address could ask
for the first, but a text can (`country="~ita"`), and the two would
have shared their results.

**The pages read the text from one parameter, `q`.** A request that
has it has its search there, and nothing else in its address is read
as a search, nor kept in the links of its page: the address is then
free for parameters that are not about the search, which the stack
notation has no place for. A request without it is read in the stack
notation, as before. All pages read their search through one function
(`getAtomParams`), so all of them take the text. A text that is no
search gets the error page of a wrong address, with the sentence of
what is wrong; so does a `q` that is given twice. A page that shows
the text again, to be corrected, is for the step that shows a search
as text.

**A page writes its links in the notation of its request**
(`getSearchWriter`). A search that came as text stays text: the links
to its other views, to its pictures and folders, to the next page and
to the searches one step away carry `q`, with the text that is
written for the search, and no other search parameter. A search that
came in the stack notation keeps it, and so do the links that start
a search (the home page, the lists, the place and the camera of a
picture), until they are written in the language. For the steps, the
cache of the searches now keeps the search that a step leads to,
where it kept its address.

**The empty text is the search for everything**, and not the same as
no search: its pages write `q` in their links, with nothing after it.

**`/search` leaves out the alternatives that find nothing when it
chooses folders or pictures.** A plain word is a list of
alternatives, one for each of many fields, of which some are about
the single shot, so by its terms alone it would always be shown as
pictures (part 5). The alternatives that find nothing in the library
now don't count for that choice, as in the quick search. Unlike the
quick search, they stay in the search: the address that `/search`
redirects to has the whole search, as it was asked. (Since
2026-12-19 the search runs without them, which changes nothing of
what it finds.) That rule, its
alternatives and what it costs are in [Folders or
pictures](2026-12-17-folders-or-pictures.md#the-alternatives-that-find-nothing-2026-12-17).

### Alternatives

**Leading a typed search to its address in the stack notation**, so
that the pages need no change. Rejected: that notation stops at 50
parameters, which four plain words pass (part 5), and it is to be
removed.

**Writing every link as text from now on**, also for a search that
came in the stack notation. Rejected for this step: every address
that the pages write would change before the search box is switched
over. It is what the removal of the stack notation does.

**Reading the text together with the other parameters**, as terms
that must all match. Rejected: an address whose only search is `q`
is the point, and nothing writes such an address.

**A limit on the length of the text**, as the quick search has (200
characters). Rejected: the work grows with the terms, not with the
characters, and the text of a search can be longer than the text
that was typed (several values after one field are written back as
alternatives, part 4), so a page could be refused the text that
another page wrote for it.

**Counting what was written**, a word as one. Rejected: a word is a
dozen terms to run and a value of a field is one, so the limit would
either allow too many words or too few values.

**Refusing a text by its words and values before its atoms are
built.** The canonical form compares each term with all the others,
so a text of thousands of different words takes a while to read
before it is refused for its size, and the text has no limit on its
length. Not done: a text of 12,000 characters is read in under 0.1 s
and one of 48,000 in 1.4 s (below), which a search at the limit can
also take to run; such a check is a few lines if longer addresses
turn out to matter.

### Measurements

Measured with a program that is not in the repository, on a
generated library of 100,000 pictures in 2,000 folders (optimised
build, GHC 9.10.3, a cloud machine with 4 cores, the median of 5
runs, nothing cached).

What a search costs to run, as pictures and as folders:

| Search | Atoms | Pictures | Folders |
|--------|-------|----------|---------|
| One plain word, of seven tried | 13 or 14 | 71 to 188 ms | 38 to 69 ms |
| The same word on its fields that find something | 1 to 5 | 0 to 98 ms | 0 to 34 ms |
| Three words | 41 | 70 ms | 70 ms |
| Fifteen words that nothing has | 196 | 56 ms | 55 ms |
| The numbers 1 to 12 as words | 193 | 394 ms | 29 ms |
| 199 values of the people, which together find every picture | 200 | 262 ms | 2 ms |
| 199 years, which find every picture | 200 | 2,727 ms | 5 ms |
| 33 levels of terms that are on no field | 199 | 89 ms | 2 ms |

So a word in every field costs up to 0.2 s where the same word on
the fields that find something costs up to 0.1 s. More words that
are not found together cost no more, since a picture that the first
word doesn't find is not asked about the others. The costly searches
are the ones that find most pictures through many alternatives.
Since 2026-12-19 a search runs on the alternatives that find
something, which is the second row of the table (see [Folders or
pictures](2026-12-17-folders-or-pictures.md#the-alternatives-that-find-nothing-2026-12-17)).

What reading a text costs, before any search is run: 79 ms for 2,000
different words (12,000 characters), 1.4 s for 8,000 (48,000
characters) and 2.9 s for 12,000, all refused for their size; 1.4 s
for 12,000 values of one field and 44 ms for 2,000 levels of terms
on no field, refused as well; 88 ms for one word written 12,000
times, which is read as that word; 29 ms for a word inside 12,000
parentheses and 7 ms for one after 12,000 minus signs.

### Consequences

- This step is visible, where the ones before it were not. A search
  can be typed into an address: `/search?q=…` leads to its folders
  or its pictures, and the pages after it keep the text. Nothing
  links to it yet; the search box still runs the quick search
  (`/search/quick`, whose parameter is also `q`).
- A search with alternatives can now open as folders where it opened
  as pictures, in the stack notation as well.
- A search that both notations can write has two addresses for now,
  one in each. The cache of the searches has one entry for both.
- A page reached without a search writes its links in the stack
  notation, so a search that starts from a link of the application
  stays in that notation.
- A search of more than fifteen plain words is refused (of more than
  twelve, for the words that the most fields read), where a longer
  text of terms on fields is read.

## Part 7: the search box (2026-12-18)

### Context

After part 6 a search could be typed into an address as text, and
nothing led there. The two search boxes, of the navigation bar and of
the home page, still sent what was typed to the quick search, which
has words and named fields but no alternatives, no negation and no
groups, and which turns the words into an address in the stack
notation.

The pages of a search tell the person which search they show, with a
description of its atoms (such as "country is Italy"). A plain word
of the language is an atom for each field that it is searched in
(part 5), so the description of two typed words was a list of some
thirty atoms.

### Decision

**Both boxes send their text to `/search`**, in the parameter `q`
that they already used. From there on the search is the text of part
6: it is read by the language, leads to its folders or its pictures,
and stays text in the links of its pages.

**A page tells a search that came as text by its text**, as the
language writes it (`getSearchDescriber`), and any other search by
the description of its atoms, as before. The text that is written is
the canonical one, so it can differ from what was typed (`Alice AND
2022` is told as `alice 2022`). The search for everything has no
text and is described.

**The quick search is not removed here.** Its page stays under its
address until a change of its own takes it out, together with the
notices of the filters that it skipped. The manual no longer
describes it.

**Nothing else changes for a text that can't be read**: it gets the
error page of part 6, with the sentence of what is wrong. The box of
that page is empty, so the text has to be typed again.

### Alternatives

**Sending the old address of the quick search on to `/search`.**
Rejected: addresses of before need not be kept, and the address is
taken out with the quick search.

**Trying a text that the language can't read as plain words**, as
the quick search did with what it couldn't read as a field. Rejected:
a mistyped field would be searched as a word and find nothing,
without a word on why, which is what the sentences of the mistakes
are for.

**Filling the box with the text of the page's search**, so that it
can be changed in place. Left for the step that shows a search as
text, which also has to say what the box shows for a search that
came in the stack notation.

**Describing the atoms of a typed search in a shorter way**, such as
by the fields that find something. Rejected: the text is what the
person wrote, and the page would describe a search that is not the
one of its address.

### Consequences

- What is typed into a search box means something else in a few
  cases: `and`, `or`, `not`, a minus before a word, parentheses and
  double quotes are read as the language reads them, where the quick
  search took them as text, and a colon after a name that is no field
  is refused, where the quick search took the whole as a word. Such a
  text is searched as it is when it is in double quotes.
- An empty box searches for everything, where the quick search
  refused it.
- A typed search is no longer limited to ten words and 200
  characters, but to the 200 atoms of part 6.
- No filter of a typed search is skipped, so its page has no notice
  of skipped filters: a word that nothing has finds nothing.
- An anonymous visitor of a public site who names the problems in a
  typed search is refused, where the quick search read the text as a
  plain word.
- The quick search has no page that leads to it.

## Part 8: the quick search removed (2026-12-18)

### Context

Since part 7 no page led to the quick search (`/search/quick`), but
its page, the functions that built its search and the notices of the
filters that it skipped were still there. The notices were for it
alone: of the fields that it tried a word on, the quick search
dropped those that found nothing, and told the person which, in
parameters of the address that it led to (see [the record of the
notices](2026-11-29-notices-not-in-session.md)).

### Decision

**The quick search is removed whole**: its address and page, the
functions of the indexer that built its search, with their limits of
ten words and 200 characters, and the notices of skipped filters with
their parameters (`skipped-…`). A page of a search reads its search
from its address, and nothing about how the search was made.

### Alternatives

**Keeping the notices for the language**, to tell which fields of a
plain word find nothing. Rejected: the language drops no field (parts
5 and 6), so nothing is skipped, and a list of the fields that don't
have a word says little to the person who typed it.

**Keeping the address, leading on to `/search`.** Rejected in part 7.

### Consequences

- `/search/quick` is an unknown address. A bookmark, or the search
  shortcut of a browser, that used it has to name `/search` instead,
  with the same parameter `q`; the changelog says so.
- An address in the stack notation that still has the parameters of
  a notice (`skipped-…`) is refused, as with any unknown filter.
- What the tests of the quick search checked of the fields that only
  a named search uses is checked of the plain word (part 5).

## Part 9: a search shown, corrected and explained (2026-12-18)

### Context

After part 7 a typed search ran the language, but the person had
little to go on. The search box of the page that showed the results
was empty, so a search was changed by typing it again. A text that
could not be read got the plain page of an invalid request, with the
sentence of what was wrong and, again, an empty box. And what can be
written was told only in the manual, outside the application.

### Decision

**The search box of the navigation bar is filled with the text of
the address** (the parameter `q`) as it is there, by the layout of
every page. On the pages of a search that is the search as the
language writes it, since `/search` and the links of a page lead to
them with that text (part 6); on the page of a text that can't be
read, and of an address changed by hand, it is what was typed.

**A text that can't be read gets a page of its own**
(`searchMistake`), with the status 400 as before. It has the
sentence of what is wrong, written as a sentence of a page
(`asSentence`: a capital, a full stop), the text in a second box
that has the focus, and a link to the help. Every page that reads a
search answers so, not only `/search`, since the text of an address
can be changed by hand. A request that asks for JSON gets the answer
of an invalid request, as before.

**A help page (`/search/help`) is worked out from what reads the
fields** (`fieldsHelp`): of each field its names, what its values
are, whether a plain word is searched in it and whether `no:` and
`has:` take it, and the words of `is:`. Each row links to the list
of the field's values, which the application already has. The
examples are a list in the code, and each is a link that runs it; a
test reads every one. The home page and the page of a mistake link
to the help.

### Alternatives

**Filling the box also on a page whose search came in the stack
notation**, with the text that the language writes for its atoms.
Left out: the layout would have to read the search of every page a
second time, and those pages get the text in their address when the
links of the application are written in the language, which fills
their box with no more code.

**Showing a search as parts that can each be removed** ("chips").
Rejected for now: the text is what the person wrote and can change
anywhere; parts need a place in the text for each term, which the
tree of a search doesn't keep.

**Pointing at the place of a mistake in the text**, or offering the
corrected text as a link. Left out for the same reason: a mistake
has no position. The sentence names what it is about (the field,
the value, the sign), and the box under it has the text.

**Signs of comparison as their mathematical characters in what a
page shows.** Rejected: the box has to hold what is easily typed,
and a page that shows the same search in two spellings asks which of
them is right.

**The help as a part of the manual only.** Rejected: it is not at
hand where the mistake is made, and a list of fields written by
hand falls behind the fields.

### Consequences

- The table of the fields and the lists of names on the help page
  can't say something else than the language reads: a new field,
  another name or a new word of `is:` is there without a change to
  the page. The examples and the sentences around the lists are
  written by hand; a test reads every example. What the values of a
  field with its own words are is not on the page, which links to
  the list of those that the library has.
- The help leaves out the fields that the visitor can't search by
  (the problems, for an anonymous visitor of a public site).
- A page whose search came in the stack notation still has an empty
  box, until the links of the application are written in the
  language.
- The second search box of the home page is never filled: the home
  page has no search.
- The sentences of the mistakes stay as they are written for any
  use, in lower case and without a full stop; only the page makes
  sentences of them.

## Part 10: the links in the language (2026-12-18)

### Context

The search box sends the text of a search, and a page reached with
it writes its own links with the text (part 6). Every other search
still started in the stack notation: the links to the search for one
value (a city of a folder, a person of a picture, a row of a list of
values, a button of the home page), the redirects to the folders of a
year, and the searches of the curation page and of the home page's
"on this date". Their pages answered in the same notation, so the
application had two kinds of addresses for one search, a page told
its search in words or as text depending on where it came from, and
the search box was filled on some pages only (part 9).

### Decision

**Every link of the application writes its search as text.** The
links to one value build the atom for the value of the symbol and
write it with the language (`valueSearchParams`): `country=Italy` for
the whole value of a text field, `rating:5` and `kind:birthday` for a
number and a fixed value, `no:country` for what has no value. The
value is taken as the lists of values have it, so a name with any
characters is the whole value, and a list that groups its numbers
links to the comparison or the range of a group.

**The pages write text whatever their address has.** A page that
writes its links in the notation of its own address keeps the two
kinds of addresses alive; with the application's links in the
language there is nothing left to answer in the stack notation, so
the pages write text alone (`writtenSearchParams`). An address in the
stack notation is still read, and leads on to addresses with text.

**The tests ask as the application does.** The tests of the pages
ask their searches as text, so that they keep their meaning when the
stack notation is no longer read.

### Alternatives

**A term that finds the values that contain the text**
(`country:italy`) in the links to one value. Rejected: such a link
stands for one value, and `country:man` would also find Germany and
Oman for a country named Man; the whole value is what the link wrote
before.

**Writing the address of a year without a value that can be a year**
(`/search/folders/by-year/soon`) as no search at all. Rejected: the
address has what was asked, so its page can say what is wrong with
it, as for a text typed in the box; the link is written as the term
that was asked (`year=soon`).

### Consequences

- The application's own addresses have the search in `q` alone, so
  their pages tell the search by its text and have it in the search
  box.
- The search for everything, where a link keeps it, is the empty
  text (`?q`).
- The lists still name the groups of their numbers by a text that
  has the comparison in front or is a range (`<=0.95`, `2..2.5`),
  which only the reader of a value alone understands (`buildAtom`);
  the link of a group is written from the atom, in the language.

## Part 11: the stack notation removed (2026-12-18)

### Context

Since part 10 nothing in the application writes a search in the stack
notation. The pages still read it from an address without the text
of a search, so every parameter of such an address was part of a
search: an address could carry nothing else (but for one parameter
that the reader left out by name, `keep-view`), and a parameter that
was no filter was refused.

### Decision

**The search of an address is the text in `q`, and nothing else.**
The pages no longer read the stack notation (`getAtomParams`). An
address without `q` has no search, which the pages show as the
search for everything, and its other parameters are free for what is
not a search; a page's own links don't keep them.

**The notation leaves the indexer**: its reader, with the stack of
its operators, the tilde of a contained text, the `no-` names and
the limit of 50 parameters, and its writer. The reader of a value
alone stays (`buildAtom`), for the values that the lists have, and
the lists of numbers name their groups for it themselves
(`stepRangeKey`).

**A page tells its search by the text in every case**
(`searchDescription`). Only the search for everything, which has no
text, is told in words.

### Alternatives

**Refusing an address in the old notation**, with a page that points
to the search box. Rejected: the pages can't tell such an address
from one with parameters that are no search, short of keeping the
names of the fields as parameters that mean a refusal, which is the
restriction that this step lifts. An old bookmark shows everything,
and the changelog says to run the search again.

**Reading the old notation for a release more**, and leading on to
the address with the text. Rejected: old addresses need not be kept
(see the Decision of this record), and reading them keeps the whole
notation in the code.

**Naming the groups of the lists by an atom instead of a text.** Not
now: the lists give each row a text as its key, which the pages also
sort and filter by, and changing what a row is reaches every list.
The text of a group is read by `buildAtom` alone and is in no
address.

### Consequences

- An address in the stack notation, as an old bookmark has it, shows
  everything where it showed its search. It is not refused, as the
  Consequences of this record first had it ("no longer open").
- The properties of part 3 that compared the language with the stack
  notation did not go with it, as that part expected: they now
  compare it, for numbers and fixed values, with the reader of a
  value alone (`buildAtom`), which the tests also ask which values a
  field reads. The property of part 4 that compared with the
  notation's writer is gone.
- The descriptions of a search in words (`atomDescription`) are
  gone, as no page shows them any more. Two of their wordings stay:
  that of the search for everything ("any and all pictures", in
  `searchDescription`), and that of the row of a list for what has no
  value ("has no country information"), which is now in the symbol's
  definition, next to the atom of the missing value (`sdMissing`).
- The manual describes one notation; the list of the filters is the
  list of the fields.

## Part 12: the date field (2026-12-23)

### Context

The four fields of a picture's date (`year`, `season`, `month` and
`day`) each ask about one part of it: `month:june` is every June, and
`day:25` the 25th of any month. A span of days had no term of its own.
It could only be pieced together from these fields. `month` and `day`
take no range, so a span that crossed a month had to list its days:
the days around a New Year were two groups of terms that name every
day.

### Decision

**A field `date`, whose values are dates: a year, a month of a year
or a day** (`DateValue`, in `Indexer.DateValue`). A date is written
`2019`, `2019-06` or `2019-06-15`, and in no other way: four digits
for the year, two for the month and for the day of the month. A text
in another spelling is refused with a sentence that shows the three
forms (`UnreadableDate`), and so is a date that the calendar doesn't
have (`2019-02-30`).

**A date stands for all its days, and the atom compares days**
(`Date (NumOp Day)`). Each sign picks the end of the date that it is
about:

| Written | Finds the pictures taken |
| --- | --- |
| `date:2019-06`, `date=2019-06` | from the first to the last day of June 2019 |
| `date<2019-06` | before its first day |
| `date<=2019-06` | on its last day or before |
| `date>2019-06` | after its last day |
| `date>=2019-06` | on its first day or after |
| `date!=2019-06` | before its first day or after its last |
| `date:2019-06..2019-08` | from the first day of June to the last of August |

A range may name its dates in either order: when the first one starts
after the second one ends, the range runs from the second to the first
(`daysFromTo`). A range with one end is a comparison, as for numbers.
`!=` becomes two alternatives: before the date, or after it. For a
date of one day, the comparison `OpNe` alone says that.

So a date or a range has one atom, however its days are written:
`date:2019`, `date:2019-01..2019-12` and
`date:2019-01-01..2019-12-31` are the same search, with one entry in
the cache of the searches. Two comparisons can still find the same
days with two atoms, as `date>2019-05-31` and `date>=2019-06` do.

**The writer gives a short text for the days, with both ends of a
range alike** (`writtenDays`, and the `AtomValue` instance of
`DateSearch` in the indexer). A range that is exactly a year, a month
or a day is that date. Any other range has two dates of one form:
years when it starts with a year and ends with one, months when it
starts and ends with a month, and days otherwise. So the first half
of a January is written `date:2019-01-01..2019-01-15`, and not as the
shorter `date:2019..2019-01-15`. A comparison names the year, else
the month, that starts or ends on its day: `date>=2019-01-01` is
written `date>=2019`.

**Dates are a fourth kind of field** (`DateAtoms`, next to those of
text, of numbers and of fixed values). A field of numbers reads one
number from a value and compares with it. A date is a first and a last
day, and the sign says which of the two is compared.

**A picture is found by the day it was taken on** (`pictureDay`, as
the four other fields read it). **A folder is found by the days of
its pictures, and by its own date** (`pdDate`). The folder's own date
finds a folder without a dated picture. The year has the same rule
(`folderYearMatches`), so `date:2019` and `year:2019` find the same
folders and the same pictures. A property of the indexer's tests
checks that for every comparison. The same test of a folder says
whether a search for pictures can skip it. A search by date alone is
shown as folders, as one by year is.

**The list of the field's values is by month** (`dateStats`): a
month is a date, so each row is a search that finds the pictures it
counts, and a library has far fewer months than days.

**A month of a year or a day that is typed without the field is
searched as a date** (`2019-06`, `2019-06-15`): the field is one of
those that a plain word is searched in (part 5), next to the texts
that hold the word, such as the name of a folder that starts with its
date. A year typed alone stays with the field of years
(`leavesWord`). Its days find what the year finds, so the word would
be searched twice for the same pictures.

### Alternatives

**An atom that keeps the date as it was typed** (a year, a month or a
day, as the megapixels keep the digits of a typed count). Rejected:
one search would have several atoms, each with its own entry in the
cache, and every code that reads the atom would work out the days
again.

**Dates as a field of numbers**, with a type for a span of days that
has an order. Rejected: `<` and `<=` compare with different ends of a
date, which no order on spans says.

**More spellings**: `15.06.2019`, `06/07/2019`, the names of the
months, a month or a day of one digit. Rejected: the second is June 7
to some readers and July 6 to others, and each further spelling is
one more rule to explain. The one spelling sorts as text and is what
the folders of many libraries start their names with.

**`!=` as the negation of the date** (`-date:2019`). Rejected: after
`!=`, a field of numbers finds what has another value, not what has
none. A picture without a date is found by `no:date`, and by the
negation.

**A list of every day.** Rejected: thousands of rows for a library of
some years.

**A date only after the field's name.** Rejected: a text in the one
spelling of a date is hardly meant as anything else, and the texts
that hold it are still searched.

### Consequences

- A year before 0 or after 9999 has no four digits, so the atom for a
  day of such a year is written as a text that is refused. No text
  means such an atom.
- `date!=2019` is written back as `date<2019 or date>2019`. It
  counts as three parts in the size of a search (two values and what
  joins them), while `year!=2019` counts as one.
- A search by year steps to the years before and after it (see the
  record on the steps of a search). A search by date doesn't step
  yet.
- The time of day and dates that depend on today (`last-month`) are
  no part of the field.
- The tests of the fields know a fourth kind of field. The reader of
  a value alone (`buildAtom`) reads a date without a sign, as all its
  days.

## Part 13: the days of every year (2026-12-23)

### Context

A search for the same days in every year (a birthday, the days around
a New Year, today's date in earlier years) had two terms to build on:
a month (`month:december`) and a day of any month (`day:23`). A span
of days had to list its days, and a span over two months was two
groups of terms. The date field (part 12) has spans, but each of its
dates has a year.

### Decision

**A field `on`, whose values are days of the year without a year: a
month or a day of a month** (`CalendarValue`, in
`Indexer.CalendarDay`). A month is written with its English name
(`december`), and a day as that name, a dash and the day of the month
(`december-23`). A month stands for all its days. A text that is
read as neither is refused with a sentence that shows a day and a
month (`UnreadableCalendarDay`), and so is a day that no year has
(`february-30`).

**A value is read in more spellings than the one that is written.**
The short name of a month, of three letters, is read too (`dec-23`).
A name is read in any case, and a day with a zero before it or
without (`december-05`, `december-5`). The writer gives the long
name in small letters, and the day without a zero. So a search that
was typed as `on:Dec-05` is shown as `on:december-5`.

**The atom holds a span of days of the year**
(`EveryYear (OnDays (CalendarSpan from to))`), which finds the
pictures taken on one of these days in any year. A span whose first
day comes later in the year than its last one runs over the end of
the year: `on:december-24..january-6` is the last days of a year and
the first days of one. So the two values of a range stay in the order
in which they were written. The date field, unlike this one, puts the
two dates of a range in order. A range with one end runs to the end
of the year (`on:december-24..`), or from its start
(`on:..january-6`).

**A day of the year is kept as that day of the year 2000**
(`CalendarDay`). That year is a leap year, so it has every day that a
year can have. Two days then compare as they come in a year.
February 29 is a day as any other: `on:february-29` finds the
pictures taken on a February 29. A month or a span that holds that
day finds them too.

**The signs are `:`, `=` and `!=`.** The first two mean the same, and
`!=` finds what was not taken on these days, for a value and for a
range. That includes the pictures without a date, as with a month
(`month!=june`). The comparisons are refused: a year goes round, so
every day of the year is both before and after any other.

**The writer gives one value for a day or for a month, and two values
of one form for any other span** (`writtenSpan`): two months when the
span starts on the first day of a month and ends on the last day of
one, and two days otherwise. So a range with one end is written back
with both: `on:december-24..` becomes
`on:december-24..december-31`. The negation is written with `!=`.

**Days of the year are a fifth kind of field** (`CalendarAtoms`, next
to those of text, of numbers, of fixed values and of dates).

**A picture is found by the day it was taken on, and a folder by the
days of its pictures**, as by the month. The folder's own date is not
asked: it places a folder in a year, not on a day of every year. A
search by the field is shown as pictures, as one by the month or by
the day is.

**The list of the field's values has a row for each day of the year
on which a picture was taken** (`calendarStats`), under its name
(`December 23`): 366 rows of days at most, in the order of the year,
and one row for the pictures without a date.

**A plain word is not searched in the field.** The long name of a
month that is typed alone (`december`) is searched by the `month`
field already, which finds the same pictures. A short name (`dec`)
or a day (`december-23`) that is typed alone is searched as text.

**The home page has three links to searches by this field: for
today's date, for this week (Monday to Sunday) and for this month.**
`allPicsDiv` takes the server's day (`localToday`). `spanAround`
gives the days of each of the three spans, and the link holds these
days (`on:december-21..december-27`).

### Alternatives

**Days of the year as dates without a year** (`date:12-23`).
Rejected: the date field compares with `<` and `>`, and puts the ends
of a range in order. A year that goes round has neither.

**The comparisons of numbers for the atom** (`NumOp`), as the date
has them. Rejected for the same reason: its range has a lower and an
upper end, and a span over the end of the year has none.

**No field: a way to write the search with `month` and `day`.**
Rejected: a span is then a term for every day, and the days around a
New Year are two groups of them.

**The month by its number** (`on:12`, `on:12-23`), as at the end of
a date (`2019-12-23`). Rejected: `on:12` can as well be read as the
twelfth day of every month, and `12-11` leaves open which of the two
numbers is the month. A name has one reading.

**The number of the day in the year** (1 to 366). Rejected: a day
after February has one number in a leap year and another in the
other years.

**Words for the days around today** (`on:today`, `on:this-week`,
`on:this-month`). A bookmark of such a search would show other days
on each day. Rejected: the same text would mean one search today and
another tomorrow. `readSearch` would need the day to read it. Or the
functions that run a search (`imageSearchFunction`,
`folderSearchFunction`) would need the day, and the cache of results
too. A search stays a function of its text alone. A page that knows
the day writes the days into its links.

### Consequences

- `no:on` finds the pictures without a date, which `no:date` and
  `no:year` find too.
- The days of a whole year can be written in several ways
  (`on:january..december`, `on:march..february`), each with its own
  atom.
- The names of the months are English, as the values of the `month`
  field are.
- The tests of the fields know a fifth kind of field. The reader of a
  value alone (`buildAtom`) reads a month or a day, and no range.
- A search that the home page links has the days in its address. A
  bookmark of it shows the same days of the year on any later day.
  The home page has the links for the current day.

## Part 14: text without the accents on its letters (2026-12-23)

### Context

A text was found in a value whatever its capitals: both were case
folded before they were compared. An accent on a letter still
counted. `tokyo` did not find `Tōkyō`, and `zurich` did not find
`Zürich`. Names of places and of people often have such letters, and
a keyboard often has no key for them.

The filter of the folders list already ignored accents, in the
browser (`normalise`, in `js/folders-logic.ts`).

### Decision

**One function folds a text for comparing: `foldText`, in
`Utils.TextFolding`.** It folds the case, takes each letter apart
into the letter and its marks (the Unicode normalization form NFD),
drops the accents, and puts the rest together again (the form NFC).

**An accent is a mark of the Unicode block Combining Diacritical
Marks**, U+0300 to U+036F (`isAccent`). These are the accents of the
Latin, the Greek and the Cyrillic letters. Any other mark stays on
its letter: the voiced mark of the Japanese kana and the vowel signs
of the Indian scripts tell one word from another.

**A few letters have no accent to drop, and fold by a small table**
(`plainLetters`): `ø` to `o`, `ł` to `l`, `đ` and `ð` to `d`, `ħ` to
`h`, `ı` to `i`, `æ` to `ae`, `œ` to `oe` and `þ` to `th`. Case
folding gives `ss` for `ß` already.

**Every comparison of a search's text with a text value now folds
with `foldText`:**

- the text of a search that a value has to contain (`makeFuzzy`), and
  each value that is compared with it (`fuzzyMatch`);
- a plain word, before any field reads it (`plainWordAtoms`), so that
  the word means the same with and without its accents for every
  field;
- the index of the library's distinct values
  (`Repository.ValueIndex`), which chooses what a plain word is
  searched in;
- the suggestions (`SearchLanguage.Completion`), for the text that is
  typed and for the part of a value that is shown as found.

So a search, the choice of its fields and its suggestions agree on
what a text finds.

**The filter of the folders list folds in the same way**: the same
accents and the same table, in `normalise`. It lowers the case and
the server folds it, so the two still differ for a few rare
characters, such as the ligature of f and i.

**The names of the fields and their own words are compared as
before**, with their accents: `month:june` has one spelling.

**A whole value is still compared exactly** (`country=Italy`,
`city=Zürich`). A suggestion writes a value in this form, with its
accents.

**A text of plain ASCII characters takes a short way**: it has no
accents, so only its case is folded. Most values are such a text.

**The marked part of a suggestion is found by position**, in the
folded value. That is the same position in the value as it is
spelled when the value folds character by character
(`foldsByCharacter`). A value that does not (`Straße`, or a value
with an accent that is a character of its own) is shown without a
marked part.

### Alternatives

**Every mark dropped**, whatever its script (the Unicode category of
marks). Rejected: it makes one word of two in scripts whose marks
are part of the spelling. The filter of the folders list did this
before.

**Two spellings of a letter** (`ü` as `u` and as `ue`, so that
`zuerich` finds `Zürich`). Left for later: it needs a second folded
form of every value with such a letter, and rules for which letters
have one. This part does not rule it out.

**A library for Unicode collation** (`text-icu`), which compares
texts by the rules of a language. Rejected: it needs a system
library, and a search has no language to choose the rules by.

**Folding in the values as they are stored**, once, when the library
is read. Rejected: the values are shown and compared exactly as they
are spelled, so each would be kept twice. The values of the index are
folded once already, when the index is built.

**Accents dropped after `=` too.** Rejected: the equals sign is how a
search asks for one value and no other, and the lists and the
suggestions link to a value in this form.

### Consequences

- A text after a colon is written back as it is folded: `city:Zürich`
  becomes `city:zurich`, as it became `city:zürich` before.
- A text of Latin, Greek or Cyrillic letters finds more than before,
  never less: what it found with its accents, it finds without them
  too.
- A text is found whether its marks were written as characters of
  their own or as part of their letters, since both sides are put
  together in the same way. So a letter no longer finds a value that
  has this letter with a kept mark written apart, as it never found
  the value with the two written as one.
- Two letters of the Cyrillic alphabet fold to others: `й` to `и`,
  and `ё` to `е`. Their marks are of the same block as the accents.
- The marks of the Arabic and the Hebrew scripts are kept, though
  they are often left out in writing.
- A text of accents alone folds to the empty text, which every value
  contains.
- A value with letters outside ASCII takes several times longer to
  fold than a plain one.
- The package `unicode-transforms` is a new dependency. It does the
  normalization in Haskell, without a system library.

## Part 15: technical fields (2026-12-29)

### Context

When a search was typed, every field was offered alike: the names of
the fields that start with the typed word came first, before the
values that hold it. A field about a technical detail of a picture,
such as how the flash fired, then stood before the place or the
person that the word was typed for. More such fields were about to
be added (parts 16 to 18).

The help page listed all the fields in one table.

### Decision

**A field can be marked as technical** (`sdTechnical` in its
`SymbolDef`): it is about a technical detail of a picture, and not
about what the picture shows, where it was taken or when.

**The search box offers the name of a technical field last**, after
the values that hold the typed word (`technicalFieldOffers`). The
other fields stay before the values. After the name and the sign of
a technical field, its words are offered as those of any field.

**The help page lists the technical fields in a table of their
own**, after the other fields.

**The mark changes nothing else.** A technical field is read,
searched and written as any field, and its list of values is where
it was.

**The two fields of the flash are technical** (`flash-source` and
`flash-mode`). The fields that follow in this record say so
themselves.

### Alternatives

**No suggestion of a technical field at all.** Rejected: the
suggestions are how a field is found by someone who does not know
its name.

**An order of all the fields by a number**, in place of a mark.
Rejected: the fields have an order already, and one mark says all
that the pages need.

**The fields that a search has to name** (`sdNamedOnly`) taken as
the technical ones. Rejected: the fields of numbers have to be named
too, such as the rating and the ISO.

### Consequences

- Typing `fl` offers the values that hold it before `flash-source:`
  and `flash-mode:`.
- The page of a field does not say that it is technical.

## Part 16: the shape of a picture (2026-12-29)

### Context

No search asked whether a picture is a portrait, a landscape or a
square. The size of a file and its orientation were known, and the
grid lays out each picture by them, but no search used them.

### Decision

**A field `shape` with three fixed values: `portrait`, `landscape`
and `square`.** It is defined as `type` and `status` are
(`ChoiceAtoms`). The help page and the suggestions follow from the
definition. The list of its values is built from the counts of the
folders (`shapeStats`).

**The field is technical** (part 15), and `is:` does not take its
values. `is:portrait` is left free for a picture that is a portrait
of a person.

**The shape is that of the picture as it is shown** (`imageShape`):
from the width and the height of the file that a browser shows, with
the two swapped if the orientation turns the picture on its side
(`displaySizeForImage`). The grid lays out a picture by the same
size.

**A picture that is nearly square is a square** (`nearlySquare`):
its longer side is at most a tenth longer than its shorter side. A
square is a shape of its own, not a landscape.

**An image that has only a movie has the shape that the movie plays
in.** Such an image is shown as a frame of the movie. The size of a
movie is read with its rotation, so a movie from a phone held upright
is a portrait. (At first such an image had no shape. The size of a
movie was known, but not how the movie is turned.)

**An image whose shown size isn't known has no shape**: a file that
gives no size, or an image without a file to show.

**`no:shape` finds the images that have no shape**, and `has:shape`
the others. The atom holds a shape or none (`Shape Nothing`), and
the counts of a folder have a count of the images without a shape,
so the list of the shapes has a row for them.

**The field has to be named.** A plain word is not searched in it:
`portrait` is a word that a keyword or a title can have.

**An image of any role has the shape of its own file.** A hidden
component has a shape too. A search for pictures doesn't look at it,
so a search by shape doesn't show it (see the record of the composite
images).

**A folder is found by the counts of its statistics** (`sShapes` in
`Stats`), which count the images of each shape. A search for
pictures skips a folder whose count is zero.

### Alternatives

**Words of `is:` as well** (`is:portrait`). Rejected: the shape is a
technical detail, and the word `portrait` says something else about
a picture too.

**The shape from the merged metadata of the image** (`imgExif`), as
the megapixels are read. Rejected: it takes the size of the raw file
first, and the picture shown is the processed one, which may be
cropped to another shape.

**A square only with both sides equal, to the pixel.** Rejected: a
picture that looks square is searched for as one, and the aspect
ratio of a square has the same limit (part 17).

**A square as a kind of landscape.** Rejected: a square crop is made
on purpose.

**No missing value**, with `no:shape` refused. This was the first
version. Rejected: the images without a shape were then found only
by the negation of every value (`-shape:portrait -shape:landscape
-shape:square`). A field that an image can be without says so in one
term.

**The folders asked by reading each picture**, without counts.
Rejected: the folders keep such counts for the type and the status,
and a search for pictures then skips the folders that have none.

### Consequences

- The negation of a shape (`-shape:portrait`) also finds what has no
  shape. `-shape:portrait has:shape` leaves these out.
- The image grid and the folder covers take the size of a picture
  from the same function (`displaySizeForImage`), so they now lay out
  an image with only a movie by the size of the movie, before its
  cover loads.
- The counts are of every image, hidden components included, as in
  all the statistics. So the list of the shapes counts more images
  than the search of a shape shows.
- The statistics of a folder have one more set of counts, so the
  repository cache has a new format.

## Part 17: the aspect ratio of a picture (2026-12-29)

### Context

The shape (part 16) tells a portrait from a landscape, and nothing
more about the sides of a picture. No search asked for the pictures
in 16:9, or for the wide ones, such as panoramas.

### Decision

**A field `aspect` with seven fixed values:** `1:1`, `5:4`, `4:3`,
`3:2`, `16:9`, `wide` and `ultra-wide`. It is defined as the shape
is, and is technical too (part 15). Every picture with a known shown
size has exactly one of the values (`imageAspect`).

**The ratio is of the longer side to the shorter side**, whichever
of them is the width. An upright picture in 2:3 has the value `3:2`.
The field `shape` says whether the picture is upright. A search for
upright pictures in 3:2 uses both fields: `aspect:3:2 shape:portrait`.

**A value is written as the ratio is, with its colon**
(`aspect:16:9`). The parser reads the first sign after the name of a
field as the sign, and any later colon as a part of the value, so the
value needs no quotes. A ratio is also read with its shorter side
first (`aspect:2:3`), and is written back with the longer side first.

**`1:1` is a nearly square picture**, with a longer side that is at
most a tenth longer than the shorter side. These are the pictures of
`shape:square`: the two share one limit (`nearlySquare`).

**The values are bands that follow one another without a gap.** A
picture that is not nearly square has the nearest of the ratios 5:4,
4:3, 3:2, 16:9 and 2:1, and the last of these is the start of `wide`.
The nearest is taken in proportion: the border between two ratios is
their geometric middle, so a picture on the border is as many times
wider than the one ratio as it is narrower than the other. With the
longer side given in times the shorter side, the bands are:

| Value        | From | Up to |
| ------------ | ---- | ----- |
| `1:1`        | 1    | 1.1   |
| `5:4`        | 1.1  | 1.29  |
| `4:3`        | 1.29 | 1.41  |
| `3:2`        | 1.41 | 1.63  |
| `16:9`       | 1.63 | 1.89  |
| `wide`       | 1.89 | 3     |
| `ultra-wide` | 3    |       |

A camera rounds the sides of a picture to whole pixels, and to sizes
that its sensor and its file format take: a picture in 3:2 can be of
4288 by 2848 pixels. Each ratio is well inside its band, so such
sizes keep their value.

**`ultra-wide` starts where the longer side is three times the
shorter side**, as in a panorama of several frames. `wide` is what
lies between: 2:1, 21:9 and the like.

**The list of the ratios keeps their order**, from the square to the
ultra-wide ones. Every row has a note on what makes pictures of that
ratio: the cameras, the films and the prints, such as "full frame
and APS-C cameras, 35 mm film" for `3:2`. The note is there to say
what such a picture looks like. It does not give the limits of the
band, which are in the manual.

**`no:aspect` finds the images that have no aspect ratio, and the
field has to be named**, both as for the shape. An image has no
aspect ratio exactly when it has no shape.

### Alternatives

**A number, compared as the megapixels are** (`aspect>=2`,
`aspect:1.5`). Rejected: a ratio is known by its two numbers, and a
field of numbers would need a rule for how near a picture must be to
the number that was asked.

**A narrow band around each ratio, and a value `other` for the
rest.** This was the first version: a ratio took the pictures within
a fiftieth of it, and `wide` started at 2:1. Rejected: the bands had
gaps, so a picture in 16:10 or one cropped a little was `other`, a
value that says nothing about the picture. With the nearest ratio, a
picture cropped freely is listed under a ratio in which it was not
made, and that is the better of the two: a search for `aspect:3:2`
then finds the pictures that look like it.

**Borders at the middle of the two numbers** (the arithmetic
middle). Rejected: a ratio is a proportion, and the geometric middle
is the one that treats both neighbours alike. The two differ by less
than a hundredth here.

**A note with the limits of each band** in the list ("the longer
side is 1.41 to 1.63 times the shorter"). This was the first version
of the notes. Rejected: the numbers say nothing of what the pictures
look like, and where a band ends matters little to someone who reads
the list.

**A wider band for `1:1`** (up to a fifth). Rejected: its limit of a
tenth is that of `shape:square`, and the two stay one.

**The width to the height**, so that `2:3` and `3:2` are two values.
Rejected: it doubles the values, and the shape already says which
side is the longer.

**More ratios** (16:10, 7:5, 2:1, 21:9). Left out for now: each is a
line in `ImageAspect` and in `imageAspect`, and can be added when it
is asked for. Until then 16:10 is in `3:2`, 7:5 in `4:3`, and 2:1
and 21:9 in `wide`.

**Another spelling of a value** (`3x2`, `3-2`), with no colon in it.
Rejected: a ratio is written with a colon, and the language reads
it.

### Consequences

- `aspect:1:1` and `shape:square` find the same pictures.
- A value holds more than the pictures made in its ratio: `3:2` has
  the pictures in 16:10 too, and every picture cropped to a ratio in
  its band.
- The limits are fixed in the code. Adding a ratio moves the borders
  of its two neighbours.
- The statistics of a folder have one more set of counts, so the
  repository cache has a new format again.

## Part 18: the role of an image with composite images (2026-12-29)

### Context

The model knew which image is a composite image, such as a panorama
or a stack, and which is a component of one (`ImageRole`). Only the
pages of an image showed it. A composite image could be searched for
by the form of its file name alone.

A search for pictures looks at the images that browsing shows, and
shows each image that matches as itself (see the record of the
composite images). So a condition on the role of an image can be an
ordinary one, on the image itself.

### Decision

**A field `role` with three fixed values: `plain`, `composite` and
`component`.** Every image has exactly one of them (`roleName`), so
each image that a search looks at is found by exactly one of the
three values. The field is defined as the shape is, and is technical
too (part 15). `is:` does not take its values.

**The role comes from the links of the image** (`ImageRole`). A
composite image is one also when none of its components exist. A
component is one whether it is hidden or not.

**`plain` is a standard image.** The list of the roles and the
manual describe it so, by what it is, and then add that it is neither
a composite image nor a component. Described by the other two roles
alone, such an image reads as if it lacked something.

**Hidden is no role.** A hidden component is a component without an
output of its own, and browsing leaves it out. Which images a search
looks at is not a condition of the search: it is decided before the
conditions are tested (`searchLooksAt`). So `role:component` shows
the components that browsing shows, which are those with an output
of their own.

**A search by role is not about the files.** Only a search that
names a file or a problem looks at the hidden components too
(`atomIsAboutFiles`), and a role in such a search is then tested on
them as on any image.

**The field has no missing value**, since every image has a role.
`no:role` is refused.

**The field has to be named.** A plain word is not searched in it:
`composite` is a word that a keyword or a title can have.

**A folder is found by the counts of its statistics** (`sRoles` in
`Stats`), which count every image, hidden components included, as
all the statistics do. The list of the roles has a note on each
role, and the note of the components says that the count includes
the hidden ones.

### Alternatives

**A fourth value for the hidden components**, or `component` for the
shown ones only. Rejected: both kinds are components. Whether one is
hidden depends only on whether it has an output of its own.

**Two values, without `plain`.** Rejected: an image that is neither
would be found only by excluding both values, and the list of the
roles would have no row for it.

**A search by role that is about the files**, so that
`role:component` lists every component. Rejected: a search would then
show images that browsing hides because of one of its conditions.
What a search looks at is to be chosen by a word of its own, which
is not designed yet.

**Words of `is:` as well** (`is:composite`). Rejected, as for the
shape.

### Consequences

- A panorama or a stack is found without knowing how its files are
  named (`role:composite`).
- `-role:composite` is exactly the other pictures that browsing
  shows.
- The hidden components can't be listed by their role alone. With a
  term about the files they can, such as a part of the file name.
- The list of the roles counts more components than the search of
  `role:component` shows, by the hidden ones.
- The statistics of a folder have one more set of counts, so the
  repository cache has a new format again.
