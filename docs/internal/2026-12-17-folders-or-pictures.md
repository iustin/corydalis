# Folders or pictures: what a search is shown as

Date: 2026-12-17. Status: accepted.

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
