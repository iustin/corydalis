# Folders or pictures: what a search is shown as

Date: 2026-12-17. Status: accepted. Extended on 2026-12-17 with [the
alternatives that find
nothing](#the-alternatives-that-find-nothing-2026-12-17), and on
2026-12-19 with the library's statistics, the search that runs and
the index of values.

## Context

A search can be asked of the pictures or of the folders, and the two
give different answers (see "Atom searches on images versus folders"
in the user manual). Most links name the page they want: the views of
a search's folders and of its pictures link to each other, with the
search kept. But a link to a search as such (`/search`, used by the
home page, the image and folder pages, the camera and lens pages) and
a quick search (`/search/quick`) name no page, so the server chooses
one and redirects to it. It chose by three rules:

- A search that can't find pictures (such as one by event, by kind of
  event or by folder class; see `atomFindsFiles`) was shown as
  folders.
- Any other search was shown as pictures, in the view of pictures
  that the browser showed last (the last-view cookie: grid, list or
  one by one).
- The cards of the home page linked the values of five symbols (year,
  country, province, city, location) without going through `/search`
  at all: their handler (`itemDiv`) sent them straight to the folders,
  as all the pictures of a year or of a country are rarely what such
  a link is followed for.

So the same search led to different pages by where it came from: a
country was shown as folders from its card, and as pictures from the
page of an image taken there, or when typed as `country:…` in a quick
search. And the third rule knew single terms only: a year together
with a country was shown as pictures.

The last-view cookie had a fourth value, the list of folders, from
the time when the view shown last also decided between folders and
pictures. No page had set it for a long time (the folders' views
have a cookie of their own), and it is removed with this change, so
that the cookie says only how pictures are shown.

## Decision

The search itself says what it is shown as, by one rule that reads
its terms.

Each symbol says whether it is about the **folder as a whole** or
about the single **shot** (`sdAsFolders` in its definition, see
[One definition per search
symbol](2026-12-03-search-symbol-definitions.md)). About the folder
as a whole is what its pictures mostly share: the country, province,
city and location, the year, the folder and its class, the event and
its kind. Everything else is about the shot: the people and keywords,
the title and caption, the rating, the season, month and day, the
camera, the lens and the exposure, the type, the status, the file
name, the problems. The flag is named after what it does, and not
"occasion", which is the name of a kind of event.

`atomShowsPictures` then answers for a whole search:

- a search that can't find pictures is shown as folders, as before;
- a search with at least one term about the shot is shown as
  pictures, wherever in the search the term is (in a list of
  alternatives, or negated);
- a search by terms about the folder as a whole alone is shown as
  folders;
- the search for everything, which has no terms, is shown as
  pictures.

`/search` and the quick search read it, and show pictures in the view
of the last-view cookie, or folders in the view of the folders'
cookie. The cards of the home page link through `/search` like every
other link to a search, and the list of five symbols in their handler
is gone: the rule gives the same answer for them.

The rule is a default for the links that name no page. A link that
names one is followed as it is, so the folders of a search are one
click away from its pictures, and the other way round, and nothing
overrides that choice. The pages that list the values of a symbol
(`/list/…`) are of that kind: each row links to the folders and to the
pictures by name, so they are unchanged.

## Alternatives

**The view shown last decides** (a cookie that also remembers
folders). Rejected, and it is what the fourth value of the cookie
was: what was looked at last says little about what the next search
asks for, and the same link then leads to different pages from one
day to the next.

**A longer list of symbols in the handler of the cards.** Rejected:
it covers the links of those cards only, not the same search typed or
linked from another page, and not a search of two terms.

**Counting the results**: folders when a search finds more pictures
than a page comfortably shows. Rejected: the answer would depend on
the library, and change as it grows, for a link that stays the same;
and it needs the search to run before the page is chosen.

**Weighing the terms** (the majority, or the first one). Rejected as
harder to predict, for no clear gain: one term about the shot is
enough to say that pictures are asked for (a person in a country is
a search for pictures of that person), and the rule can be said in
one sentence.

**One field of three values** in place of `sdFindsFiles` and
`sdAsFolders` (only folders, the folder as a whole, the shot).
Rejected: the two are combined differently over a search.
Alternatives can find pictures if one of them can, while a search is
about the folder as a whole only if all its terms are. Two plain
flags, each with its own function over a search, say that directly. A
test checks what ties them: a symbol that can't find pictures is
about the folder as a whole.

**A parameter that states the page** (show this search as folders),
carried by the links. Not needed for now: the pages already link to
each other, each to a page that it names. It may come back with a
text form of the search, which could hold such a word.

## Measurements

None: the rule reads the symbols of a search, and nothing of the
library.

## Consequences

- A search by place, year, folder or event, alone or combined, is
  shown as folders also when it is typed in a quick search or
  followed from an image's or a folder's page, where it was shown as
  pictures. A year together with a month, or a country together with
  a rating, is shown as pictures.
- A word of a quick search without a symbol is tried as several
  symbols, and those that find nothing are dropped, so what such a
  search is shown as follows from what the word matched: a word that
  only matched countries and folder names leads to folders, one that
  also matched a keyword leads to pictures. A word that matched
  nothing keeps all its symbols, so such a search is shown as
  pictures, with nothing found.
- Whether a symbol is about the folder as a whole is one line of its
  definition, and a test lists the symbols that are, so moving one is
  a small, visible change. A new symbol has to say it.
- What a search finds, as folders or as pictures, is unchanged.

## The alternatives that find nothing (2026-12-17)

### Context

The rule reads the terms of a search, and one term about the shot
anywhere in it gives pictures. That suits a search whose terms were
chosen one by one. A plain word of the search language is not such a
search: it is a list of alternatives, one for each field that reads
the word of those that a search doesn't have to name, a dozen or
more (see [the plain
word](2026-12-17-search-language.md#part-5-the-plain-word-2026-12-17)),
and some of those are about the shot. By the rule, every search with
a plain word would be shown as pictures, also the name of a country
or a year, where the quick search shows the folders: it drops the
fields that find nothing before the rule is asked.

### Decision

Where `/search` chooses, the alternatives that find nothing in the
library don't count. `foundAlternatives` gives the search without
them: of each list of alternatives in it, those that match a picture
or a folder, each asked on its own, whatever the other terms of the
search are; where none does, they all stay. `atomShowsPictures` is
asked about that search. The redirect carries the search as it was
asked, which means what it meant.

The lists are those among the terms that must all match, and those
under a negation: that is where the words of a search are. A list
inside an alternative (`(spain ann) or hike`) is left as it is, so
each part of a search is tried on the library once at most, however
the search is nested.

So a word that only countries and names of folders have leads to the
folders, and a word that a person or a keyword has as well leads to
the pictures, as with the quick search. A word that nothing has
keeps all its fields, and leads to the pictures, with nothing found.

The rule is for every list of alternatives, not for plain words
alone, and for both notations of a search: `country:spain or
person:bob` leads to the folders when no picture has that person.

With it, where a search with alternatives leads depends on the
library, which the rule avoided when counting the results was
rejected above: the same address leads to the folders until a
picture gets that word as a keyword, and to the pictures after. That
is accepted for alternatives, since the other answer is wrong for
most typed words, and since what the search finds doesn't change with
it. A search without alternatives, as the links of the application
write them, is still chosen for by its terms alone.

### Alternatives

**A plain word always shown as pictures**, by the rule as it was.
Rejected: a year or a country typed as a word is a usual search for
folders.

**Recognising the plain words of a search**, and dropping the fields
of those only. Rejected: a word is nothing but its alternatives once
it is read, and the same reason holds for any list of which one
alternative finds nothing.

**Asking each alternative together with the other terms** of the
search (the person in that country, not the person). Rejected: it is
a search of the library for every alternative and every combination,
and what a word is about doesn't depend on the other words.

**Looking inside the alternatives as well**, for the lists that they
have. Rejected: a list inside a list would be tried once for each
list around it, so a search nested on purpose could ask for many
times the work of running it, and the words of a search are never
inside an alternative unless they are written so.

**Keeping only the found alternatives in the search that the
redirect carries**, as the quick search does. Rejected: the search
would mean what the library held on the day it was typed, and its
address could not be written back as the words that were typed.

### Measurements

On the generated library and with the program of [the text in an
address](2026-12-17-search-language.md#part-6-the-text-in-an-address-2026-12-17)
(100,000 pictures in 2,000 folders, the median of 5 runs), what a
search that is typed as text pays: choosing, and then the search
itself, which the page that it leads to runs once, as pictures or as
folders, and keeps. The last column is for comparison only: what the
quick search of the search box (`/search/quick`, which the language
is to replace) takes to choose for the same words. A search typed as
text never pays it. The numbers are of a run of their own, on a
slower machine than that record's, so they compare with each other
and not with its table:

| Search | Choosing | The search, as pictures | or as folders | The old quick search, for comparison |
|--------|----------|-------------------------|---------------|--------------------------------------|
| One plain word, of seven tried | 85 to 158 ms | 103 to 253 ms | 62 to 118 ms | 559 to 680 ms |
| Two words | 209 ms | 102 ms | 87 ms | 1,163 ms |
| Three words | 300 ms | 78 ms | 89 ms | 1,586 ms |
| Five words | 475 ms | 99 ms | 83 ms | 2,989 ms |
| Ten words of one letter | 772 ms | 185 ms | 198 ms | 4,952 ms |
| Eleven words | 956 to 1,104 ms | 83 to 97 ms | 69 to 77 ms | refused |
| Fifteen words that nothing has | 1,503 ms | 93 ms | 95 ms | refused |
| The numbers 1 to 12 as words | 47 ms | 551 ms | 35 ms | refused |
| 199 values of the people, of which 45 find nothing | 2,388 ms | 392 ms | 5 ms | refused |
| 199 years | 12 ms | 3,803 ms | 6 ms | refused |
| 33 levels of terms that are on no field | 97 ms | 89 ms | 3 ms | refused |

An alternative that finds something stops at the first picture or
folder found. One that finds nothing is asked of every folder, and of
the pictures where the folders can't answer for them (a negation, a
type, a status, a file name), which is most of the cost. (Since
2026-12-19 the folders answer for the type, the status and the
problems too, from their counts and statistics.) So the most
that choosing costs is for a search at the limit of its size with
alternatives that find nothing: about 1.5 s for fifteen words, and
2.4 s for the values of a field. The search itself costs most when
many alternatives find most of the pictures (see the measurements of
the search language): 3.8 s for the 199 years as pictures.

A folder is asked once. The test that says whether its pictures may
match (`folderMayMatch`) passes every folder that the search finds,
so a folder that fails it is neither found nor looked into, and for
most terms that test is the whole answer. Asking all the folders
first and the pictures after, as a first version did, took about
twice as long in the same run: 148 to 308 ms for one word, and 2.7 s
for the fifteen.

**Since 2026-12-19, the library's statistics answer for the text
fields that they keep.** An alternative on the country, the
province, the city, the location, a person, a keyword, the title,
the caption, the camera, the lens or the flash mode is no longer
asked of the folders. A folder answers such a term from its
statistics alone, and the statistics of the whole library are the
sum of its folders', so the same test on them gives the same answer.
A value that many folders share is then tested once, and a value
that the library doesn't have costs no pass over the folders. Every
other alternative is asked as above.

Choosing, on a generated library of the same size in a run of its
own (so these compare with each other, not with the table above),
once where one picture in four has a caption of its own, and once
where every picture has one:

| Search | Captions | Before | With the statistics |
|--------|----------|--------|---------------------|
| One plain word, of nine tried | on one in four | 40 to 91 ms | 0.4 to 10 ms |
| One plain word, of nine tried | on all | 70 to 150 ms | 0.4 to 50 ms |
| Eleven words that the library has | on one in four | 648 ms | 45 ms |
| Eleven words that the library has | on all | 1,046 ms | 283 ms |
| Fifteen words that nothing has | on one in four | 945 ms | 53 ms |
| Fifteen words that nothing has | on all | 1,605 ms | 400 ms |

With a caption on every picture, the captions are most of the
library's distinct values, and each of them is still read and
compared for every word. (The index of values, below, ends that.)

**Since 2026-12-19, a search also runs without the alternatives that
find nothing.** The searches that list the pictures and the folders
of a search (`buildImageMap`, `buildFolderMap`, `foldersFoundByDay`)
match by the search that `withoutUnfound` gives: of each list of
alternatives those that find something, as above, and an empty list,
which matches nothing, where none does. What the search finds is the
same. Whatever depends on the terms of a search is not asked of that
search: the page that a search leads to is chosen as above, where a
list of which nothing is found stays whole, and what is shown for a
hidden picture, the text in the address and in the search box, and
the place in the cache of the searches are those of the search as it
was asked.

Of the terms that must all match, each is worked out only when a
picture or a folder gets to it, so the words after one that no
picture has are not asked of the library at all. An alternative on a
field that only the pictures answer (a file name, a problem, a type,
a status) is asked of all the pictures when it finds nothing, also
where the other terms of the search would have left few to test:
such a search can take longer than before.

The first run of a search, in the same run as the table above, with
a caption on one picture in four (pictures, then folders):

| Search | Before | Without what finds nothing |
|--------|--------|----------------------------|
| A plain word that is a country, of 6,700 pictures in 134 folders | 63 ms, 65 ms | 24 ms, 9 ms |
| A plain word that is a keyword, of 4,000 pictures | 220 ms, 47 ms | 66 ms, 22 ms |
| A word that nothing has | 75 ms, 76 ms | 9 ms, 9 ms |
| Eleven words that the library has, but nothing has together | 58 ms, 51 ms | 9 ms, 8 ms |
| Fifteen words that nothing has | 62 ms, 59 ms | 6 ms, 5 ms |
| The numbers 1 to 12 as words, of 53 pictures | 409 ms, 30 ms | 397 ms, 33 ms |

With a caption on every picture, the first five take 37 to 113 ms
as pictures where they took 105 to 222 ms. The last row is the kind
of search that stays slow: nearly all its alternatives find
something, so little is left out.

**Since 2026-12-19, an index of the library's distinct values
answers whether a field has a value that contains a text.** A plain
word is that question for each of twelve text fields: the ten whose
values the statistics keep (all those above but the flash mode), the
names of the folders and the names of their declared events. For
each of the twelve the library keeps its distinct values as one
text: each value with its case folded once, as a search folds it,
and with a line break after it (`Repository.ValueIndex`). The
question is then one search of the typed text in the text of the
field, where the statistics fold and compare each value again for
every word, and where the folders were asked one by one about their
names and their events.

The line breaks keep a text from being found across two values. A
text that has a line break itself gets no answer from the index, as
a value may have line breaks too: such a term is asked of the
statistics or of the folders, as are the terms that compare a value
whole and those that ask for a missing value.

The index is a part of the library in memory. The functions that set
the folders and the statistics of a library (`setRepoDirs`,
`setRepoExif`) are the only ways to set them, and each sets its part
of the index, so the index is always that of the library that holds
it. The repository cache doesn't store it: a library read from the
cache gets its index from the same two functions, so the format of
the cache is as it was.

One text for each field was chosen over an index of the words of the
values. Both were measured on 200,000 generated values, for a list
of the values that contain what is being typed, which the search box
may show later: the index of words answered somewhat faster, but
took 1.2 seconds to build and 58 MB, where the texts took 49 ms and
less than 10 MB. The texts are searched by the `text` library's own
search.

Choosing, on the generated library of the tables above. The column
of the statistics is that of the table above; the column of the
index is a later run of the same program on the same library:

| Search | Captions | With the statistics | With the index |
|--------|----------|---------------------|----------------|
| One plain word, of nine tried | on one in four | 0.4 to 10 ms | 0.4 ms at most |
| One plain word, of nine tried | on all | 0.4 to 50 ms | 2.0 ms at most |
| Eleven words that the library has | on one in four | 45 ms | 2.7 ms |
| Eleven words that the library has | on all | 283 ms | 12 ms |
| Fifteen words that nothing has | on one in four | 53 ms | 5.1 ms |
| Fifteen words that nothing has | on all | 400 ms | 23 ms |

A search that runs asks its alternatives the same question, so its
first run gains as well. With a caption on one picture in four
(pictures, then folders; the first column is that of the table
above, the second is from the later run):

| Search | With the statistics | With the index |
|--------|---------------------|----------------|
| A plain word that is a country, of 6,700 pictures in 134 folders | 24 ms, 9 ms | 9 ms, 0.8 ms |
| A word that nothing has | 9 ms, 9 ms | 0.2 ms, 0.1 ms |
| Eleven words that the library has, but nothing has together | 9 ms, 8 ms | 1.8 ms, 1.2 ms |
| Fifteen words that nothing has | 6 ms, 5 ms | 0.7 ms, 0.6 ms |

Building the index took 17 ms where one picture in four has a
caption (27,350 distinct values, 1 MB of text) and 63 ms where every
picture has one (103,350 values, 4 MB). It is built when a scan
ends, before its library is shown, and when a library is read from
the cache.

### Consequences

- A search without alternatives is chosen for without looking at the
  library, as before: the links of the application cost what they
  did.
- A typed word costs a look at the library for each of its fields
  before its page is chosen, about a fifth of what the quick search
  takes for the same; the pages of the search after that don't choose
  again. (Since 2026-12-19 the library's statistics, and then its
  index of values, answer most of these looks, and the search that
  runs asks its alternatives once more: the tables of that date have
  what both cost.)
- Where a search with alternatives leads can change as the library
  does. What it finds doesn't depend on that.
