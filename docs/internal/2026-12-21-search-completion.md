# Suggestions for a search that is being typed

Date: 2026-12-21. Status: accepted.

## Context

A search is a text in the search language (see [A search language
written as text](2026-12-17-search-language.md)): plain words, and
terms on fields such as `country=Japan` or `month:june`. A plain word
is searched in more than a dozen fields at once, and finds whatever
holds it, so a word that is a city, a part of a person's name and a
part of a few folder names finds all of those together. The exact
search needs the field's name and the value as it is spelled, and
the one who types knows neither for sure: the fields are listed on
the help page only, and the values on the page of each field.

The library already keeps, for each text field in which a plain word
is searched, the field's distinct values as one text with their case
folded (the index of values, see [Folders or pictures: what a search
is shown as](2026-12-17-folders-or-pictures.md)). It answers whether
any value of a field holds a text, in one search of that text, which
is what choosing between folders and pictures asks.

## Decision

While a search is typed, the search box offers what its last term
could become, and a picked offer writes the exact term. The server
works the offers out; the script of the box only asks for them and
shows them.

**What is offered.** The text of the box up to the caret is read for
the term that it ends with (`unfinishedTerm` in
`SearchLanguage.Parser`, built from the parser's own readers of a
word, a phrase and a field, so that it can't disagree with the
parser about where a term starts).

- A plain word of two characters or more is offered the fields whose
  name starts with it, under any of their names, and the values of
  the library that hold it. One character is offered nothing: nearly
  every field has a value that holds it, so the offers would say
  nothing about what is meant.
- After the name of a field and its sign (`city:`), the values of
  that field alone are offered, from the first character on, and
  before it: with nothing typed yet, those that the most pictures
  have. A field with words of its own (`month:`, `is:`, `has:`) is
  offered those of its words that start with what is typed.
- Nothing is offered inside a list of values or a range, after a
  phrase that is closed, after a sign that compares numbers, for a
  field of numbers, and for the text fields whose values are not
  offered (see below). A term that is written right after another
  with nothing between them (`"italy"fra`) is offered nothing either:
  what a pick wrote would run into the term before it.

**Which values.** Those of ten fields: country, province, city,
location, person, keyword, camera, lens (its name and its
specification), and the names of the folders and of the events. The
titles and the captions are left out. They are sentences, each of
its own picture: a row of a list can't show one, an exact search for
one finds one picture, and there are as many of them as pictures
that have one, where the ten fields have far fewer values than the
library has pictures (3,325 for 100,000 pictures in the generated
library that was measured, see below). A plain word still finds
them. File names, problems and the mode of the flash are not searched
by a plain word and are not text that someone types towards, and the
fields of numbers have no values to complete. Of the ten fields, a
value that is the empty text or has a line break is not offered: a
row would show the one as nothing, and the box of a search holds one
line and drops the line breaks of a text that is put into it, so the
pick would search for another value.

**Which order.** A value that starts with the typed text comes before
one in which a later word starts with it, and that before one that
has it inside a word; among the values of one place, those that more
pictures have come first. For a plain word, at most four values of a
field are taken, and the best ten of all fields are offered, so that
one field with many values that hold the word leaves room for the
others. After a field's name, ten of its values are offered. The
fields come before the values, except the technical ones, whose names
come last (2026-12-29, see part 15 of [A search language written as
text](2026-12-17-search-language.md)).

**What a row says.** A field is offered with what a search by it is
for, in a few words that each field's definition has (`sdSearchBy`:
"search by province or state"), because the name alone tells nothing
to someone who doesn't know the language. A field is offered by its
own name; where the typed word is the start of another of its names
only, the row says that name too (`sta` offers `rating:` with "search
by rating (also written stars:)"). A value is offered with its
field, its count (pictures, or folders for an event), and the typed
part marked.

**What a pick writes.** The exact term and a space: `city=Kyoto`, in
quotes where the value needs them, written by the language's printer
so that it reads back as that value. After `!=` the sign is kept. A
field's own word is written with the sign that was typed
(`month:june`). A field that was typed under another of its names is
written with its own: `people:ro` gives `person=Rosa`. A field's name
is written with a colon and no space, after which its values are
offered at once. The box keeps the text and the focus,
and nothing is searched until the search is sent as before: a pick
is a step in writing a search, which often has more terms, and a
library of pictures is not searched one keystroke at a time. Each
offer carries the whole text of the box up to the caret as it is
once picked. The script replaces the text with it, and counts no
positions: the server counts characters and a browser counts UTF-16
units, which differ for some texts.

**Where the values come from.** The index of values. For the ten
fields it now also keeps, for each value, where it starts in the
text of the folded values, how the value is spelled, and its count
(`CountedValues` in `Repository.ValueIndex`). One search of the
typed text over the text of a field gives every place where a value
holds it; each place is mapped to its value by the starts, and the
best few values are kept while going. At most 20,000 places are read
in a field, so that a short text in a field with many values is
still answered at once; what is missed then is a better value among
those not reached, in an answer that the next character replaces.
With nothing typed after a field's name there are no places to
read, and the limit doesn't apply: each value of the field is looked
at once for its count.

**The address.** `/search/complete?q=…` answers with the list as a
piece of a page (`templates/searchcomplete.hamlet`), in the `html`
field of a JSON reply: a list box with a row for each offer, and in
each row's `data-writes` the text that a pick writes. The list and its
rows carry no ids, as a page can have two search boxes: the script
names them where it puts the list. The address needs a login where the
search does, and offers a visitor only the fields that they can search
by, with their values. A text of more than 500 characters is offered
nothing.

**The box.** The script of the search boxes (`js/suggest.ts`, its
logic in `js/suggest-logic.ts`) asks the server for suggestions for
the text up to the caret, once the typing has paused for 120 ms. A
letter typed before the answer arrives stops that request. Each box
remembers its last 50 answers until the page is left, so a letter
typed and deleted needs no request. The arrow keys move through the
rows. Enter or a click writes a row into the box. A written field
is followed by the list of its values at once. Any other row writes a
finished term, and nothing is asked after it. With no active row,
Enter runs the search, as in a box without suggestions. Escape closes
the list, and so does leaving the box.

Each row has the text that replaces the text up to the caret when
the row is picked. That text is only right for the text that the
list was asked for. So the script acts on a list only while the text
up to the caret is still the same. After another letter, the old
list stays visible until the new one arrives, but neither Enter nor a
click picks one of its rows. Nothing is asked with the caret inside a
word either: a pick replaces only the text up to the caret, and the
rest of the word would be left after the written term.

The list opens under its box. When it does not fit there and there
is more room over the box, it opens over the box. That is the case
on the home page, whose box is at the end of the page. The script
measures this and tells the style sheet how much room the list has to
the edges of the window.

A request that fails shows no list, and the box works as it does
without suggestions.

The script asks nothing for a text of one character. The server
suggests nothing for one: a plain word gets suggestions from two
characters on, and the shortest field with its sign has two.

**Which boxes.** Every search box: the navigation bar's on every
page, the home page's, and the one of the page that says what is
wrong in a search. The templates give each box the address of the
lists in `data-suggest-url`. The navigation bar's box gets it only
for a visitor who may ask for suggestions (`maySuggest` in
`Foundation`). The login page has that box too, and each request
from there would be refused.

**Without a login.** A visitor who must log in first gets 401 from
the address, and no redirect to the login page, as the script asks for
JSON. A request for HTML would be redirected, and the server would
remember its address as the place to go to after the login: a visitor
whose session ended while a search box was open would land on the bare
list after logging in again. (Until 2026-12-23 the reply was HTML, and
the server had an exception for such requests, as for those for the
further pages of the image grid.)

## Alternatives

- **The script works the offers out**, from the lists of values sent
  to the browser. The browser would need every value of the library,
  in a second copy to keep fresh after each scan, and a second reader
  of the search language in another programming language, to tell
  what the last term is and how a value is quoted. The two readers
  would drift apart.
- **Data instead of a piece of a page.** The script would then decide
  how a row looks and what it says, and would need the same knowledge
  of fields, words and counts again. With a piece of a page, what is
  offered and how it is told is in one place, next to the language,
  and the script handles a list of rows whatever they are.
- **An index of words** (each word of each value, sorted, searched by
  the start of a word). Measured for an earlier plan on generated
  values: answers under a millisecond, but more than a second to
  build and tens of megabytes for 200,000 values, and it finds no
  text inside a word. The one folded text was there already, is built
  in milliseconds, and answers fast enough for the values that are
  offered (see the table below).
- **Hide the list at every letter**, until the one for the new text
  is there. Then no older list could be picked from, and the script
  would not need the rule above. But the list would disappear and
  come back at each letter of a word typed slowly.
- **Scroll the page to a list that has no room under its box.** The
  page grows by the list and shrinks again when the list goes. A
  press on the home page's search button closes the list, the page
  jumps, and the button is no longer under the mouse when it is
  released. The end-to-end tests found this.
- **Suggestions from the first character.** They cost nothing more,
  which is no reason to show them: one character matches most of the
  library. After a field's name the field is known, and its most
  frequent values are useful even before a character.
- **A pick that runs the search at once.** That fits a search for one
  thing in one step. Here a pick is often the first of several terms,
  and running a search of a large library on every pick would show
  pages that nobody asked for.
- **Titles and captions among the values.** See above; with them the
  number of values to read grows from thousands to as many as there
  are pictures with a caption, and reading 20,000 places then gives
  an arbitrary part of them.
- **The typed word kept as the value (`city:kyo`)**, which finds what
  contains it. The exact value is what the row showed with its count,
  so the search finds what was offered, and reads as what it means.

## Measurements

Measured on 2026-12-21, with the code of the commit that adds this
record, in a cloud sandbox with 4 cores, GHC 9.10.3, built without
the `dev` flag (`-O2`). The library is generated in memory: 2,000
folders of 50 pictures each (100,000 pictures), in which the
ten fields have 3,325 distinct values together (2,000 of them names
of folders, 500 of events, 400 locations, 150 cities, 150 people).
Each number is the median of five runs of `suggestions` for a text,
with the result fully evaluated. The answer of the address adds the
request itself, which was not measured here.

| Typed | Time | What it reads |
| --- | --- | --- |
| `c` | 0.002 ms | nothing: one character |
| `cou`, `city12`, `per`, `person1` | 0.03 to 0.08 ms | a few to 150 places |
| `zz` (nothing has it) | 0.02 ms | ten searches that find nothing |
| `on` | 0.15 ms | 550 values of two fields |
| `fo` | 0.5 ms | every folder name once |
| `er` | 1.3 ms | every folder name and 150 people |
| `city:`, `lens:`, `event:` | 0.05 to 0.1 ms | the counts of one field |
| `folder:` | 0.25 ms | the counts of 2,000 names |
| `folder:f` | 1.0 ms | every folder name once |
| `month:ju`, `is:mo` | 0.008 ms | the field's own words |
| `has:` | 0.08 ms | 26 names of fields |

The index of values is built in 27 ms for this library (a quarter of
its pictures have a caption), the same as before it kept the starts,
the spellings and the counts. It is built once for each scan and
when the library is read from its cache.

The limit of 20,000 places is not reached in this library, whose
largest field has 2,000 values. It was measured on 2026-12-19 with
an earlier form of the lookup, on the captions of the same kind of
generated library, which are not offered but have that many places:
those of `a` in 100,000 captions were read in 52 ms without the
limit and in 3.1 ms with it.

## Consequences

- The search language has one more module that must follow it: a new
  field with words of its own lists them in its definition
  (`ChoiceAtoms`), and every field says what a search by it is for
  (`sdSearchBy`). The tests hold the lists against the names of the
  fields' values, so a value whose name is not listed fails them.
  Another spelling that a field reads (the number of a month) is no
  word of it and is not offered.
- A text field whose values should be offered is added to
  `valueFields` and gets counted values in the index.
- The counts are those of the whole library, not of what the rest of
  the search already finds: `year:2019 ky` offers Kyoto with all its
  pictures. Offers narrowed by the search so far would have to run
  that search on every pause in the typing.
- What a row looks like is decided by the server's template; the
  script and the style sheet of the search box depend on its
  structure (a list box, its rows, `data-writes`).
- Not offered, and possible later on the same parts: values that were
  typed with a slip, saved searches, and numbers or dates.
