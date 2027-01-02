# Corydalis user manual

## Basic usage

If you are only interested in the image view capabilities, then
there's not much to it:

- open the web interface (after following the steps in the
  [installation guide](install.md))
- start browsing either from the year, person, location or keyword
  view
- or search by a combination of criteria, e.g. "Switzerland mountains
  2017", showing all pictures from (guessed) country Switzerland, with
  (guessed) keyword "mountains", taken in the (again guessed) year
  2017
- or, browse by folder type (on the Curate page)

Once you select a search (or category), you're shown its pictures, by
default in image browse mode, or [the folders](#the-folders) it found,
depending on what the search asks (see [Folders or
pictures](#folders-or-pictures)). In the image browse mode you can
scroll up and down, and clicking on a picture takes you to the
dedicated image viewer, where you can then navigate back and forth in
the same virtual image list as the browse mode was showing.

This "browse mode" is one of the three available modes for looking at
things. The other two are:

- folder/image listing, which is an old-school tabular view, mostly
  for details on the files.
- and the dedicated image viewer, designed for fast, sequential view
  of images.

In the dedicated viewer, you see one image at a time. Available
controls:

- left/right (keyboard keys, or swipe for touchscreens): move backward
  (previous) and forward (next) in the list of pictures; this switches
  automatically to next folders, in the order of the folders' views
  (by date), based on the current search, also from a picture that the
  search doesn't find (opened from its folder, for example), to the
  pictures that it finds around it. A search that finds no pictures,
  such as one for folders by kind of event, counts as the search for
  everything;
- space key: move forward (next picture), or play movie (if the current
  picture is a movie); in case of playing a movie, if the end was
  already reached, it will also advance to the next item;
- `f` or up arrow (keys), or tap the image with two fingers: go
  full-screen, if the browser allows it;
- `r` (key), or tab: go to a random image in the whole library;
- `u` (key): go back to the folder view; `B` and `L` go to the folder
  too, always as a grid, respectively as a list;
- `[`/`]` or `page up`/`page down` (keys): go to the previous,
  respectively next, folder;
- `p` (key): play the current movie (if any);
- `home`/`end` (key): go to the first, respectively last, image in the
  current folder;
- `+`/`=` and `-` (keys), or the mouse wheel: zoom in and out; `0`
  goes back to fitting the image to the screen, `1` to `4` zoom to
  100% to 400% of its actual size, and `z` toggles between fitting it
  and 100%; when zoomed, drag the image, or use alt and the arrow keys
  (with shift for larger steps), to pan;
- `i` (key): show or hide the image information over the image;
- `o` (key): open the image information page, whose previous and
  next buttons move through the same pictures as the viewer, and keep
  its search;
- `a`/`A` (keys): [flag](#flagged-images) the image, respectively
  un-flag it;
- `b`, `l` and `d` (keys): switch to the image grid, the image list,
  respectively the folders (in the view used last), for the current
  search;
- `backspace`/`delete`/ `<` (keys): navigate backwards in history
  (useful in full screen mode).
- `>` (greater than): navigate forwards in history.
- `m` or `.`: open the navigation menu (bottom right).
- `/`: go to the search box, leaving full screen mode; `escape` goes
  back from it.
- `h`: go to the home page;
- `?`: show shortcuts help.

And that is it. The image advancing flows continuously from one folder
to the next, so in theory you could go to the very first image in
your collection and keep scrolling through all of them.

Note: some browsers prevent alphanumeric key entry in full screen mode.
Thus, keys such as `u`, `p` or `r` don't work in this mode, and one has
to use "whitespace" keys such as left/right arrows, space, tab, etc.

The theme button in the navigation bar (a half-filled circle, a sun or
a moon) switches between the automatic colour theme, which follows the
light or dark setting of your system, and the light or dark one. The
choice is remembered by the browser (per browser, not per user).

If you want to understand more how Corydalis looks at pictures, read
on.

### Keyboard shortcuts

Some of the viewer's keys work on the other pages too. `?` lists those
of the page you are on. On every page:

- `/`: go to the search box, with its text selected, so that typing
  replaces the search. `escape` leaves the box again;
- `h`: go to the home page.

On the image grid, the image list, the folders, and the pages of a
folder and of an image, these keys show the page's search in another
way (without a search, they show everything):

- `v`: the viewer. It opens at the image of an image's page, at the
  first image of a folder's page, and otherwise at the first image
  found;
- `b`: the image grid;
- `l`: the image list;
- `d`: the folders ("directories"), in the view used last.

A search that can only find folders, such as one for an event, has no
images to show, and the keys for these then say so. On the page of an
image, as in the viewer, a search that finds no images counts as the
search for everything.

On a folder's or an image's page, there are also:

- `B` and `L`: the folder as a grid, respectively as a list. They work
  in the viewer too;
- `u`: up, from an image to its folder, and from a folder to the
  folders of the search;
- `[` and `]`: from a folder to the previous, respectively next, one;
- `a` and `A`: [flag](#flagged-images) the image, respectively un-flag
  it, on the overview of an image's page.

On the home page, `v`, `b`, `l` and `d` show everything in the same four
ways, and there are also:

- `r`: a random image, in the viewer, where `r` goes on to another one;
- `t`: what was taken on today's date, in every year.

### The folders

A search that finds folders shows them in one of two views, chosen
by the tabs below the summary of what was found; the browser
remembers the view used last.

- **Covers**: the folders by year and month, the oldest first, each as a
  picture with its name (without the date it starts with, if that is a
  day of its pictures, or the folder's own date when no picture has
  one), the icon of its kind if it is an [event](#folder-events) or
  looks like one, its date (see [Folders](#folders)), the days its
  pictures span if more than one, and the number of its pictures
  (pointing at it tells the pictures and the movies apart); the picture
  and the name lead to the folder. In a year of many folders (120 or
  more), only the events are shown as covers; the other folders of a
  month, if more than one, are behind a single item ("27 day-to-day"),
  which leads to them in the list. Following it doesn't make the list
  the view remembered.
- **List**: a [table](#tables) of the folders, with their kind,
  countries, cities and people. Where there are both events and
  other folders, a switch chooses between the events and all the
  folders; it starts at the events where the covers view folds the
  others.

Both views have, at the right of the tabs:

- a box that filters the folders by name as you type: a folder is
  shown if its name has all the words typed, in any order, ignoring
  case and accents (the date in the name counts, so `2024-03` works).
  It only looks at the names of the folders already found; for
  anything else, use the search. In the covers view, the matching
  folders are shown as one set of covers, including the ones behind
  their month's item; in the list, the box filters the rows that
  the switch lists, and says how many more match among the others;
- "Jump to", which scrolls to a year or, when the folders are of one
  year, to a month. In the covers view it is of no use while a
  filter is set, as the folders are then not grouped. In the list,
  it lists all the folders if the switch is at the events and the
  year or month has none (or none matching the name typed), and it
  doesn't offer the years or months without a folder matching the
  name typed;
- "Pictures", which leads to the pictures that the same search
  finds (not always all the pictures of the folders shown), as a
  grid, one by one, or as a list. It is of no use for a search that
  can only find folders, such as one by events.

The covers view also has a button per kind of folder (when the
folders are of more than one kind), with the number of its folders;
pressing some of them shows only the folders of those kinds, as one
set of covers.

A folder's picture, in both views, is the one of its pictures that
stands out most: the best rated, then the one naming the most people,
then the one with the most keywords, then one with a title or a
caption; of pictures equal in all of these, the first by name. Only
the ten that stand out most are ranked: for a search that finds none
of them, the picture is the first that it finds by name (or the first
of all, if it finds none of the folder's pictures). A rejected picture
(rated below 0) comes after all the others that the search finds.

### A folder

The page of a folder starts with its name, between the links to the
previous and the next folder, and a summary: its kind if it is an
[event](#folder-events) or looks like one (with the event's name, if its
file names it other than the folder), the days of its pictures (or its
own date, when none has one), their cities and countries (the most
frequent ones; each leads to its search), the number of pictures (as in
the views of the folders: all its images) and of sub-folders, its size
(the tooltip has the files behind it), the people in its pictures, and a
warning with the number of its untracked files, which leads to them.
Below the summary, tabs choose one of three views:

- **Grid** (the default): the pictures as rows filling the width of
  the page, each picture whole (one per row on a phone), in the order
  in which the viewer shows them. In a folder with sub-folders, the
  pictures of each are under a header with its name, the days of its
  pictures, their most frequent cities and their number, with the
  folder's own pictures under "Top level", first; the sub-folders
  follow by name, with the numbers in them in their order ("day 2"
  before "day 10"), whatever the dates of their pictures. The whole
  folder is on one page, and a picture is only loaded when it comes
  near the window.
- **List**: a [table](#tables) of the pictures, with a small picture
  (which opens the viewer), the name (which leads to the image's
  page), when it was taken, the camera, the lens, the exposure, the
  focal length, the rating (if any picture has one) and the
  [status](#image-status). In a folder with sub-folders, a column
  has the sub-folder, and the table is grouped by it at first; the
  column sorts the sub-folders in the grid's order, not by name. The
  list has every image of the folder, including the ones that the
  grid and the viewer don't show on their own (the components of
  [composite images](#composite-images)). On a phone, a row is the
  picture, the name with the day, camera and exposure below it, and
  the time.
- **Details**: what else is known about the folder: where it is stored,
  its event (or what it looks like), the file declaring it and the link
  to its event page, its dates, people, type, counts and sizes of files,
  untracked files, cameras and lenses.

The browser remembers the view used last, and links to a folder (in
the views of the folders, the viewer, the image pages, the event
pages) lead to it;
the links to the previous and the next folder keep the view shown.
Following the warning for untracked files doesn't make the details
the view remembered.

At the right of the tabs:

- "Jump to" (in the grid and the list of a folder with pictures in
  more than one place: two sub-folders, or one and the folder
  itself), which scrolls to a sub-folder;
- "Slideshow", which opens the viewer at the first picture of the
  folder, to go through the pictures one by one (within a search,
  those that it finds).

A folder reached from a search still shows all its pictures, and
each of them opens in the viewer, and its name in the list leads to
its page, within that search: the viewer moves among the pictures
found, in this and in other folders, also from a picture that the
search doesn't find. A search that finds no pictures, such as one by
kind of event, counts as the search for everything, as in the viewer.

The links to the previous and the next folder follow the order of the
views of the folders, by date and then by name, however the folder
was opened. Reached from a search, they stay within it too: they lead
to the folders that it finds, before and after this one, and keep the
search.

### An image

An image's page (reached from the lists, or with `o` in the viewer)
has three views, as tabs below the image's name and a line summing it
up (its folder, date, place, camera and lens, files, and
[status](#image-status)). The buttons to the previous and the next
image lead to the same view of that image. On a page reached from a
search, they lead to the pictures that the search finds, and they, the
tabs and the links to the folder and to the viewer keep the search. A
search that finds no pictures counts as the search for everything, as
in the viewer. The viewer always has a search (the one for everything,
when none was made), and so do the pages opened from it: such an
image's page moves through the pictures as the viewer does, on into
the next folder. Only a page opened by a link without a search, such
as those between a composite image and its components, stays within
its folder. The views are:

- **Overview**: a preview (leading to the viewer), the buttons to view,
  open, download and flag the image, its main fields, how it relates to
  [composite images](#composite-images), and its files. When the image's
  metadata comes from several files (or from a composite image's
  components), each field is tagged with the kind of file it was taken
  from, with the file's name on hover.
- **Metadata by file**: each field of the image next to its value in
  each file, the files it was taken from shaded; what a composite
  image's components give it has a column too, greyed where the
  composite has a value of its own. The fields are grouped by how they
  compare: those that differ between the files first, then those
  missing in some files, those the same in all, and the MIME type,
  which each file has of its own; the fields no file has are only
  named. For a movie, the camera and lens fields inferred from other
  pictures (see [Image metadata](#image-metadata)) come before all
  these. With many files, the table scrolls sideways, keeping the field
  and the image's value in view; on a phone, each field shows its
  files' values one below the other.
- **Record**: the image's and each file's fields, with the files'
  paths (relative ones for visitors who are not logged in), sizes and
  times.

The [image metadata](#image-metadata) section says how the fields are
merged from the files.

### Tables

The tabular views (folder and image lists, camera and lens statistics,
etc.) can be sorted and filtered in the browser:

- click a column header to sort by that column, and click it again to
  reverse the order; shift-click adds the column as a secondary sort, or
  reverses it if it's already one. The headers are buttons, so this
  works from the keyboard too (tab to a header, then enter or space);
- when the table is sorted (first) by some columns, e.g. a folder's
  date, or the image list's folder, the rows are grouped by
  that column (by month, for dates), with the number of rows in each
  group;
- the boxes below the headers filter the rows; the filters of all
  columns apply at once. Text filters match anywhere in the cell,
  ignoring case, and some columns (e.g. the image status) have a
  drop-down with their values instead.

On numeric columns (e.g. image counts), a filter starting with a
comparison operator compares the numbers: `>10`, `<=5`, `!=0`, etc. The
operators are those of the number fields of a search (see [Searching
by text](#searching-by-text)): `=`, `!=` (or `/=` and `≠`), `<`, `<=`
(or `≤`), `>`, `>=` (or `≥`). Cells without a number never match a
comparison, not even `!=`. A number without an operator matches as
text, anywhere in the cell: `12` matches 12, 120 and 312.

### Image metadata

Corydalis will use the image metadata (EXIF, IPTC, XMP, etc.) in order
to extract information and allow browsing along a limited number of
criteria: people present in the pictures (if they are tagged),
locations, keywords. I plan to expand this aspect further.

An image's metadata is merged from its files: each field comes from
the first file that has it, in the order raw file, sidecar, processed
files, master movie, movies, while lists (such as the people and the
keywords) are combined from all of them. A composite image also has
the people and keywords of all its components. It also takes what it
has no value for: the ISO, aperture, shutter speed and focal length,
when all its components have the same value, and the capture time,
camera, lens and place of its first component. The image page's
"Metadata by file" view shows where each field came from.

Older cameras write into their movies the camera's model but not its
serial number, and the lens's specification but not its name. Corydalis
then infers them from the pictures of the same camera model (and, for
the lens, of the same specification), so that the movies are listed
with the camera and the lens that took them:

- If the pictures of that model in the movie's folder are all from one
  body, the movie is from that body too.
- Otherwise, it is from the body that took more than 95% of the
  library's pictures of that model (in a folder with several bodies,
  only if it is one of them). A library can hold several bodies of a
  model, such as those of other photographers.
- The lens is one that was used on that body, if there is any.

If this leaves several bodies or lenses, the movie is left as it is. The
image page marks what was filled in this way as "Inferred".

The capture time is shown as the file gives it: with its time zone
(its offset from UTC) if the file has one, else as the time on the
camera's clock, with no zone, as many cameras don't record theirs.
Nikon cameras record the zone apart from the time, as a time zone and
whether summer time was on; the zone shown is the two together, so it
is one hour off if summer time was left on by mistake.
Pictures are ordered, and their days counted, by the time on the
camera's clock, whatever its zone.

## Corydalis concepts

My workflow is that after processing the RAW, I export local JPEG
files for easy viewing. Thus, the lack or presence of JPEG files is
the criteria for "has this picture been processed", and this concept
is used for categorising folder and so on.

Also, take a look at the `config/settings.yml.sample` file, to
understand how some of the behaviours below can be configured.

### Search capability

Starting with version 0.3, the main navigation changed from the
folder-based to "search/filter" based. What this means is that once a
search has been made, the criteria are being propagated along
folder/image viewing, so you can easily view (or list) all images
tagged with keyword "flowers" and taken in a given year.

The search is image-based; i.e. all the search atoms operate on a
picture level, and if the filter is applied to a folder, if means
"does this folder contain any pictures that match the criteria?".

#### Searching by text

The search box, in the navigation bar and on the home page, takes a
search written as text. A few words are a search already:
`switzerland 2018` finds what has both. The link "How to write a
search", under the search box of the home page, leads to a short help
page (`/search/help`) with examples that can be run and the list of
the fields.

A plain word is searched in the places (country, province, city,
location), the people, the keywords, the title and the caption, the
camera and the lens, the folder's name and the event's name. It finds
the values that contain it. Capitals don't count, and neither do the
accents on letters: `tokyo` finds Tōkyō, `zurich` finds Zürich, and
`tromso` finds Tromsø. An accent is dropped, and never spelled out,
so `zuerich` does not find Zürich. A word that is a year, a month, a
season, a day of the week or of the month, or a kind of event is read
as that as well. So `2018` finds the pictures of that year, and also
a folder with 2018 in its name, and `12` finds December and every
12th.
A month of a year or a day that is written as a date (`2018-06`,
`2018-06-15`) is read as that date too. Any one of these may match.
Several words must all match, each wherever it is found. Words in
double quotes are searched as one text: `"new york"`. An empty search
finds everything.

A term can name the field to search in, with a colon: `country:italy`,
`person:ann`, `keyword:beach`. The fields are the filters listed
under [Full search API](#full-search-api), under the same names, in
any case. Some have other names too: `people` (person), `kw` and
`tag` (keyword), `state` and `region` (province), `place` (location),
`aperture` and `f` (f-stop), `shutter` (shutter-speed), `focal`
(focal-length), `mp` (megapixels), `stars` (rating), `file`
(filename) and `flash` (flash-source). What follows the name depends
on the kind of field:

- A text field (a place, a person, a keyword, a title, a camera and
  so on) finds the values that contain the text after a colon, in any
  case and with or without accents: `city:york`, `city:zurich`. An
  equals sign asks for the whole value, capital letters and accents
  included (`country=Italy`), and `!=` for what doesn't have that
  value. A value with spaces goes in double quotes:
  `city="New York"`.
- A number field (year, rating, ISO, f-stop and so on) finds a number
  after a colon or an equals sign, `!=` finds the other numbers, and
  `<`, `<=`, `>` and `>=` compare: `rating>=4`, `f<=2`. A range has
  two dots between its ends, which are both included
  (`year:2015..2018`), and one end can be left out: `iso:3200..` is
  `iso>=3200`. The numbers are written as in the list of filters:
  `shutter:1/250`, `focal:200mm`.
- The date field takes a date, which is a day, a month of a year or
  a year: `date:2019-06-15`, `date:2019-06`, `date:2019`. A date is
  written in this way only, with four digits for the year and two for
  the month and for the day. It stands for all its days, and the signs
  of a number field compare with them: `date<2019-06` is before June
  2019, `date<=2019-06` is June 2019 or before, and `date!=2019` is
  before 2019 or after it. A range runs from the first day of one
  date to the last day of the other: `date:2019-06..2019-08` is the
  three months of that summer, and `date:2019-12-24..2020-01-06` the
  two weeks around that New Year. One end can be left out here too:
  `date:2019-06..` is `date>=2019-06`.
- The field `on` takes a day or a month without a year, written
  with the month's name: `on:december-23`, `on:december`. It finds
  the pictures taken on that day, or in that month, of any year. The
  short name of a month, of three letters, is read too (`on:dec-23`),
  and the search is then shown with the long name. This field refuses
  a month as a number: `on:12` could as well mean the twelfth day of
  every month. Its range may run over the end of the year:
  `on:december-24..january-6` is the two weeks around every New Year.
  One end can be left out: `on:december-24..` runs to the end of the
  year. After `!=`, the field finds everything else, the pictures
  without a date included. The signs that compare (`<`, `>` and so
  on) are refused, as a year goes round.
- A field with a fixed set of values (month, season, day, type,
  status, kind and so on) takes one of them, in any case:
  `month:june`, `day:monday`, `type:movie`.

Some signs have other spellings: `!=` can also be written `/=` or `≠`,
`<=` as `≤`, and `>=` as `≥`.

Several values after one name, with commas and no spaces, are
alternatives: `country:italy,france` finds either. After `!=`, none
of them may match.

Three words work like fields. `has:` and `no:` take the name of a
field, and find what has a value of it and what has none:
`has:person`, `no:country`. A field that nothing is without can't
follow them: the folder, the file name, the status, the folder class,
the counts of people and of keywords, the role, and the kind of event.
`is:` takes a value without its field: a type (`is:movie`), a status
(`is:processed`), a kind of event or a category of kinds
(`is:birthday`, `is:trip`), or `is:weekday` and `is:weekend`.

Terms are joined in these ways:

- side by side, or with `and` between them, they must all match;
- with `or` between them, any one may match; `or` joins more tightly
  than a space, so `italy or france 2018` is either country, in 2018;
- a minus directly before a term, or `not`, excludes what it finds:
  `-snow`, `-person:bob`;
- parentheses group terms: `-(italy or france)`,
  `(italy 2018) or (france 2019)`.

The words `and`, `or` and `not` can be written in any case. To search
for one of them as a word, or for a text that starts with a minus or has
parentheses, put it in double quotes: `"and"`. The same goes for a text
in which a name is directly followed by a colon or by a comparison sign,
which is read as a field and refused when there is no such field:
`"http://example.org"`. Inside the quotes, a backslash keeps the
character after it, so `\"` is a quote.

While a search is typed, the box suggests what the term being typed
could be, in a list under it (over it where there is no room below):

- the fields whose name starts with what is typed, each with a few
  words on what it searches (`cou` suggests `country:`); the
  technical fields (the flash, the shape, the aspect ratio and the
  role, see [Full search API](#full-search-api)) come last, after
  the values;
- after the name of a field that takes fixed words, those words
  (`month:ju` suggests `june` and `july`);
- the countries, provinces, cities, locations, people, keywords,
  cameras, lenses, folders and events of the library that contain
  what is typed, each with the number of pictures that it finds (for
  an event, the number of folders). After the name of one of these
  fields (`country:`), only that field's values are suggested. Right
  after the colon, before any letter, these are its most frequent
  values.

The arrow keys or the mouse choose a suggestion, and Enter or a
click writes it into the box. A value is written as the term that
finds exactly it, such as `city=Kyoto`; a field is written as its
name and a colon. The search itself runs with the next Enter, so
more terms can follow. A plain word gets suggestions from its second
letter on. Titles, captions, file names, numbers, dates and days of
the year are not suggested, and nothing is suggested with the caret
inside a word.

A text that can't be read is not searched. The page says what is
wrong instead: a field that doesn't exist, with the nearest name that
does (`countri:italy`), a value that the field can't have
(`rating:high`), a name without a value, an `or` without a term on
each side, or a parenthesis that is never closed. It has the text in
a search box, to be corrected and sent again. A search can have
at most 200 parts: each value of a field is one, what joins or
negates terms is one more each, and a plain word is about fifteen.
That is a dozen plain words, or 199 values of one field.

The search is kept as text in the address of its pages
(`/search/folders/covers?q=switzerland%202018`), so such an address
can be bookmarked, and `/search?q=…` runs any search. The pages show
the search as the language writes it, which may differ from what was
typed: `Year=2015 AND (country=Spain)` is shown as
`year:2015 country=Spain`. The search box of these pages is filled
with it, so that a search can be changed without typing it again. On
a public site, searching by problem needs a login.

#### Folders or pictures

A search opens as folders or as pictures depending on what it asks,
wherever it comes from: the search box, a card of the home page, or
a link on a folder's or an image's page.

- A search that is only about what the pictures of a folder mostly
  share opens as [folders](#the-folders): one by place (country,
  province, city, location), year or date, folder name, folder class,
  or event (name or kind), alone or combined. So `country:italy`, or
  `year:2015 country:italy`, shows the folders it finds.
- A search with at least one filter about the pictures themselves
  opens as pictures: a person, a keyword, a rating, a month or a day
  of any year (`month:june`, `day:25`), a camera or lens, and so on.
  So `country:italy person:ann` shows the pictures of Ann taken in
  Italy. A search with no filter shows all the pictures.
- A search that can't find pictures, such as one by events, opens as
  folders whatever else it asks.
- Of filters that are alternatives (any of them may match), those
  that find nothing in the library don't count: Italy or the person
  Bob (`country:italy or person:bob`) opens as folders as long as no
  picture has Bob. If none of them finds anything, they all count. A
  plain word is such alternatives, one for each field that it is
  searched in. So `italy` opens as folders while only places and
  names of folders have it, and as pictures once a keyword or a
  person has it too.

The pictures open in the view used last: the grid, the list, or one
by one. The other answer is one step away: the folders' pages have a
"Pictures" menu (for a search that can find pictures), and the
pictures' grid and list have a link to the folders, both for the same
search.

#### Previous and next within a search

A search by one year (`year=2015`, alone or together with other
filters that must all match) has previous and next buttons at the top
of its pages, the folders and the pictures. They lead to the same
search, with the other filters kept, in the nearest earlier or later
year in which it finds something: on the folders' pages, a year with
folders; on the pictures' pages, a year with pictures.

A search by the whole name of one event (`event=Rome`) has the same
buttons on the folders' pages. They lead to the nearest event before
and after it for which the search finds folders, with the events in
the order in which they start (each with its earliest folder). With a
kind added (`kind=birthday`), they step through the birthdays. A
search by a part of a name (`event:rome`), or by a name that no
folder declares, doesn't step.

There are no such buttons when a search has two filters that step (two
years, or a year and the whole name of an event), or when the year or
the event is among alternatives (`or`) or excluded (`not`).

#### Full search API

The filters of a search (its atoms) are listed here: they are the fields
of a search written as text (see [Searching by
text](#searching-by-text)). The address of a search has that text too,
in its `q` parameter, and nothing else of an address is read as a
search. The links that start a search (the cards of the home page, the
lists, a folder's page) are such addresses: a country's link searches
for `country=Italy`.

The search atoms are:

- country (string)
- province (string)
- city (string)
- location (string)
- person (set of strings)
- keyword (set of string)
- title (string)
- caption (string)
- year (numeric)
- season (set): the English words for the season
- month (set): the English words for the months
- day (set): the English words for the days of the week, or 'weekday'
  (equivalent to Mon-Fri), 'weekend' (Sat/Sun), or the numerical day
  of the month (e.g. 10, or even '10th' - this helps with targeting
  searches more precisely
- date (a day, a month of a year or a year, e.g. `2019-06-15`,
  `2019-06` or `2019`): the days on which the pictures were taken,
  compared as a number is (see below); its list is by month
- on (a day of the year or a month, without a year, e.g.
  `december-23` or `december`): the days of every year on which the
  pictures were taken; it has to be named, and its list has the days
  of the year
- camera (string)
- lens (string)
- f-stop (numeric, e.g. `2.8` or `f/2.8`), the aperture
- shutter-speed (numeric, e.g. `1/250`, `0.8` or `2s`), the shutter
  speed
- iso (numeric, e.g. `400`), the ISO value at which the picture was
  taken
- focal-length (numeric, in millimetres, e.g. `200` or `200mm`): the
  focal length in the 35 mm equivalent, as the file gives it or as
  exiftool computes it from the camera's crop factor, so that cameras
  with different sensors compare by their field of view; a picture
  without one counts as missing (`no:focal-length`)
- physical-focal-length (numeric, in millimetres, e.g. `4.3` or
  `4.3mm`): the focal length of the lens as the file gives it, without
  conversion into the 35 mm equivalent; as the other numbers but the
  dates, a plain word is not searched in it, so it has to be named
  (`physical-focal-length:4.3`); its search reads every picture, which
  is slower than the others
- problem (this is what can be potentially errors; right now limited
  to exif metadata read issues); only available to logged in users, as
  the messages can name paths on the server
- type (set: movie, image, or unknown); unknown matches folders that
  contain files which are not a known image, movie, or sidecar format
- folder (string): matches folder name
- filename (string): matches image name (with any intermediate
  sub-paths)
- status (set): the image status, i.e. unprocessed, processed,
  standalone or orphaned (see [Image status](#image-status)); it finds
  pictures only, not movies or files of an unknown type
- folder-class (set): the folder class, i.e. empty, raw, unprocessed,
  processed, standalone or mixed (see [Folders](#folders)); this only
  matches folders, not images
- rating (numeric): the picture's rating (e.g. stars, from 0 to 5)
- people-count (numeric): the number of people tagged in the picture
- keyword-count (numeric): the number of keywords of the picture
- megapixels (numeric, e.g. `24.2` or `12MP`): the picture's size in
  megapixels
- flash-source: internal (or int), external (or ext), none, or any
  (or yes); a picture without flash information has no flash source
- flash-mode (string): this is mostly descriptive
- shape (set): portrait, landscape or square, as the picture is
  shown, so after it is rotated; a picture is square when its longer
  side is at most a tenth longer than the other, so `shape:square`
  also finds the nearly square ones. A movie has the shape that it
  plays in. `no:shape` finds what has no shape: an image whose size
  isn't known
- aspect (set): the aspect ratio of the picture, of its longer side
  to its shorter side: `1:1`, `5:4`, `4:3`, `3:2`, `16:9`, `wide` or
  `ultra-wide`, written with the colon (`aspect:16:9`). The ratio is
  the same whichever side is the width: `aspect:3:2` finds the
  upright pictures and those on their side, and `aspect:2:3` means
  the same. `aspect:3:2 shape:portrait` finds the upright ones only.
  Every picture has the value that is nearest to its own ratio, so
  the values follow one another without a gap. With the longer side
  in times the shorter side: `1:1` is up to 1.1 (the nearly square
  pictures of `shape:square`), `5:4` up to 1.29, `4:3` up to 1.41,
  `3:2` up to 1.63, `16:9` up to 1.89, `wide` up to 3, and
  `ultra-wide` is from 3 on, such as a panorama. So a picture in
  16:10 is found by `aspect:3:2`. `no:aspect` finds what has no
  aspect ratio, which is what `no:shape` finds
- role (set): plain, composite or component: whether the image is a
  standard image (`plain`), a [composite image](#composite-images),
  such as a panorama, or a component of one. Every image is one of
  the three. As any search for pictures, it leaves out the components
  that browsing hides, so `role:component` finds the components that
  have an output of their own
- event (string): the name of the folder's declared event, of any
  kind (see [Folder events](#folder-events)), and not its people;
  `no:event` finds the folders that declare no event
- kind (set): the kind of the folder's declared event, i.e. occasion,
  anniversary, birthday, work-trip, getaway or vacation, as in the
  folder's file (and read as leniently as there, so `worktrip` works
  too, and `kind:"work trip"`, quoted because of its space; the names
  of before, `generic` and `grand vacation`, are read in a file only);
  or a category of kinds, which finds the events of any of its kinds:
  `yearly` (an anniversary or a birthday) or `trip` (a work trip, a
  getaway or a vacation). `vacation` finds the real vacations only,
  where the former `vacation` atom also found the getaways;
  `kind:trip` is the wider search. Together with event, kind finds the
  events of a kind by name, e.g. `kind:birthday event:ann`, and
  `kind:trip event:ann` finds the trips of any kind. It can't follow
  `no:`: a folder without a declared event (a day-to-day folder
  included) has no kind, and `no:event` finds it

The event atoms only match folders, not images, for now: searching
images by them finds nothing.

The flash, the shape, the aspect ratio and the role are technical
fields: they are about a detail of a picture, and not about what it
shows, where it was taken or when. They are searched as any field.
Their names are suggested last when a search is typed, and the help
page lists them in a table of their own. All of them have to be named,
and `is:` reads none of their values. `no:` and `has:` don't take the
role, as every image has one.

Numeric atoms (e.g. year, ISO, shutter speed, etc.) allow, after the
name of the field:

- equal (`:` or `=`: `year:2015`)
- not equal (`!=`, also written `/=` or `≠`)
- lower than (`<`)
- lower or equal (`<=`, also written `≤`)
- greater or equal (`>=`, also written `≥`)
- greater than (`>`)
- a range, both ends included (after `:` or `=`, the two ends with
  `..` between them, in either order: `year:2010..2015`); a range of
  one value is the same search as the value alone

The date allows the same comparisons, each with the days of its date:
`date<2019-06` is before the first day of June 2019, and
`date>2019-06` is after its last day. A span of days is best written
as a range. `date:2019-06..2019-08` finds the folders with a picture
of these three months. `date>=2019-06 date<=2019-08` finds the same
pictures, but also a folder with one picture after May 2019 and
another before September 2019, without any in between (see [Atom
searches on images versus
folders](#atom-searches-on-images-versus-folders)).

The aperture, the shutter speed and the ISO are read as the nearest
third of a stop, as cameras set them, in the pictures and in the
searches alike: `shutter-speed=1/250` finds the pictures that their
files say were taken at 1/256 s, and `f-stop=2.8` those at f/2.83. An
aperture of f/0.95 counts as f/0.95, rather than f/1. The scales run
from 1/320000 s to 4 hours, from f/0.35 to f/128 and from ISO 1 to ISO
12800000: a picture beyond an end counts as that end (its own page still
shows its exact value), and a search beyond one is invalid. Their lists
show the values in groups, one for each classic marking: the full stops
of the shutter speeds (1/250 s also holds 1/200 s and 1/160 s) and of
the ISO speeds (ISO 100 also holds ISO 125 and 160), and the common
apertures (f/2 also holds f/2.2 and f/2.5), with a group for each end
of the scale (under f/1, f/22 and smaller). A group's links search for
the values that it holds.

The megapixels are read to the tenth, and a whole number in a search
stands for every size that rounds to it, as cameras are sold by their
rounded size: `megapixels=24` finds the sizes from 23.5 up to 24.4,
`megapixels>=24` those from 23.5 up, `megapixels<24` those under
23.5, and `megapixels=23..24` those from 22.5 up to 24.4. A number
with a decimal stands for its tenth only: `megapixels=24.2` finds the
sizes that read as 24.2, which are those from 24.15 up to just under
24.25. Their list shows the sizes in groups whose edges sit between
the generations of camera sensors (19 to 23, 23 to 28, 28 to 34
megapixels and so on), rather than on round numbers, which cameras
sold at the same size fall on both sides of.

The focal lengths are read to the nearest millimetre, so
`focal-length=28` finds the pictures from 27.5 mm up to just under
28.5 mm. Their list shows them in groups by the classic classes of
lenses, each starting at its prime: under 14 mm, 14 to 24, 24 to 35,
35 to 50, 50 to 85, 85 to 135, 135 to 200, 200 to 300, 300 to 500,
and 500 mm and longer.

In these five lists, a group's name is followed by a short note on
what its values mean: the class of the lenses ("wide", "portrait"),
what the aperture or the shutter speed does to the picture ("deep
focus", "freezes motion"), the cameras behind a size ("24 MP full frame
and APS-C"), or the light an ISO speed is for ("low light"). The notes
are rough guides, not rules: the depth of field also depends on the
focal length, so a phone's wide aperture still keeps most of a picture
in focus.

Note that `!=` on a number is different from excluding the number
with a minus or `not`. `rating!=3` means a valid, defined value that
is different, whereas `-rating:3` will also match undefined (missing)
values.

Fixed set atoms (e.g. season, month, type, etc.) only allow matches on
one of their values.

For set atoms (e.g. list of keywords for a picture), matching means one
of their elements matches the search.

String atoms (all others but `date` and `on`) allow:

- exact match of the whole value (after `=`)
- fuzzy match (after a colon; checks that the value contains the
  text, ignoring case and the accents on letters, but not
  globs/regexes)

Both numeric and string atoms support the concept of a "missing"
value, but with some quirks. A missing atom usually means "this atom
is not available for this picture" (e.g. picture with no people in it,
or with no declared city), not all string atoms support this
meaningfully, for example the filename atom.

On top of that, arbitrarily complex combinations of atoms can be made
with `or`, `not` (or a minus) and parentheses, as [Searching by
text](#searching-by-text) describes.

Example 1: _(country Italy or country France) and year 2018_ is
written `country=Italy or country=France year:2018`, as `or` joins
more tightly than a space.

Example 2: _keyword mountains and keyword not snow_:
`keyword=mountains -keyword=snow`.

Example 3: searching for all pictures taken on somebody's birthday,
e.g. _February 29th_: `on:february-29`, or `month:february day:29th`.

Note: the links of the pages themselves write a search in one form,
whatever form it was typed in: terms that must all match directly
inside others that must (or alternatives inside alternatives) become
part of them, and a term given twice among them is kept once. So a
search typed as `(a b) and (c a)` (with `a`, `b` and `c` standing for
terms) shows as `a b c` in them, with its terms in the order they were
typed in.

Note: the flash atoms are mostly Nikon-focused. Olympus for example is
not supported, as it doesn't use the "FlashSource" field, and instead
fills the "did use flash or not" using a "Flash" EXIF field that is
free-form.

#### Atom searches on images versus folders

Folder and image search differ in semantics as what a complex filter
mean; they're mostly equivalent for simple filters, and a folder
search for X means it contains at least an image that passes X.

However, even for some simple cases this fails:

- an empty search, meaning "match all", will return also folders with
  no pictures; I consider this the natural behaviour when wanting to
  list all _folders_.
- a search for "no year information" returns the folders containing
  pictures with no date information, which allows cleaning mistakes in
  the repository. It doesn't look at the folders' own dates: every
  folder has one (see [Folders](#folders)).
- a search by year (`year=2024`) also returns the folders whose own
  date is in that year, from their name or a guess, even when none of
  their pictures is. A search by date (`date:2024-06`) does the same
  with the folders whose own date is one of its days.

These exceptions show that the mapping of the atom types
between folders and images is not an exact `1:1`, so starting with
version 0.4 the meaning has changed significantly for complex
searches. Folder search now means returning the folders which can
satisfy the filter using a combination of their images, not via a
single image.

For example: `keyword=snow year:2018`. For images, this means finding
an image taken in 2018 with keyword _snow_. For folders, it means
finding the folders with have both an image tagged with _snow_ and an
image taken in 2018, possibly but not necessarily the same image.

The downside of not being able to restrict the search so much is
mitigated by the fact that image searches, in both list and view mode,
act as "virtual folders". A proper fix would be to expand the search
language with more specific atoms, which is not a good solution
either.

### Image status

The image "status" attribute is orthogonal to image viewing, and is
designed to help processing pictures. Just for image viewing, this
section can be entirely ignored. But the status atom reuses the same
status value, so this applies for searches as well.

Depending on what kinds of files are present for an image, it will be
categorised as follows:

- _unprocessed_ if we only have a raw file for it (sidecars are
  optional)
- _processed_ if we have both raw and processed outputs (sidecars
  optional)
- _standalone_ if we have a processed file but no raw file
- _orphaned_ if we only have a sidecar file

Note that movies get a status from the files of the same name (a
movie alone is processed, one with a JPEG file standalone), which says
nothing of their processing; a proper fix would be to track their
status as well, but it doesn't seem needed to me (given my workflow).
The search by status and the counts of each status leave movies, and
files of an unknown type, out: they are about pictures only.

A sidecar file is what image processing programs generate to store
metadata and/or history of changes; usually these are `.xmp` files.

For most image types, Corydalis will be able to view them no matter
the state, either by using the JPEG file directly, or by extracting a
preview from the RAW file - most RAW file include a full HD, if not
full-size preview (almost the equivalent of what would happen if you
would have shot in RAW+JPEG, usually a slightly higher compression
ratio, but otherwise the same).

See the Workflow section for the case of JPEG-only images.

### Folders

Corydalis expects the repository to be organised along directories;
for each such directory that it recognises as a "picture folder", it
classifies it into a category based on the presence or not of all file
types:

- a folder that has only raw files, which is the normal state after a
  shooting session, is categorised as _raw_
- a folder that is in the process of having the pictures being
  processed, i.e. having JPEG files for part of the raw files, is
  _unprocessed_
- a folder with all raw files having processed output is _processed_

Beside these three obvious states, there are a few additional
categories:

- a folder having only processed files, the case when a session was
  shot directly in JPEG format, is classified as _standalone_
- a folder that has both raw files (with processed output) and
  processed files without a raw file is _mixed_
- a folder only containing no pictures is _empty_

Files whose extension is not configured as raw, JPEG, sidecar, or
movie (including files with no extension, checksum files, and
`corydalis.yaml`) are not treated as pictures. They are still listed
in the details of the folder's page as untracked files (except a
`corydalis.yaml` that says what the folder is), but they are not
viewed or rendered, and their times only count for a folder's date
when it is a guess (see below).

Every folder has a date, a day. It is the day of the folder's earliest
picture; when no picture has a date, it is the first date written as
`YYYY-MM-DD` in the folder's name, wherever it stands (`trip 2024-05-04`
is dated 4 May 2024; ten such characters within a longer number, as in
`12024-05-04`, don't count). When the name holds no date either, the
date is a guess: the day of the earliest modification or change time of
the folder's files, its untracked files included, in UTC (or 1 January
1970 for a folder without any file). The scan lists each folder with a
guessed date among its errors, with the date it got; to clear the error,
add a picture with a date to the folder, or put the date in its name.
The folders of a day are in the order of their names, and so are the
events that start on the same day.

The classification of folders into only one of these categories is not
perfect; for example, an _unprocessed_ folder can contain standalone
files, but is not classified as mixed in order to simplify the
work-flow.

### Folder events

This is work in progress, so its details may still change.

A folder can be marked as an event, by putting a `corydalis.yaml` file
in it (in any of the trees having that folder), for example:

    name: Grandma's 80th
    kind: birthday
    people: [Grandma, Alice]

The `kind` is one of `occasion` (the default: an event of no narrower
kind, such as a dinner or a concert), `anniversary` (a date that comes
back every year and is no birthday), `birthday`, `work-trip`,
`getaway` (a short trip for leisure, from a long day out to a long
weekend) or `vacation` (a real vacation, usually of a week or more).
Spaces, dashes, underscores and case don't matter, so `Work trip` is
read as well. The `name` and the `people` are optional, the name being
the folder's if left out (or empty). A file may still say `generic` or
`grand vacation`, as an occasion and a vacation were called before. A
category of kinds (`yearly`, `trip`) is only searched by, and is no
kind for a file: an event is of one kind. The `kind` can also be
`day-to-day`, for a folder that is not an event (the name and people
are then ignored):

    kind: day-to-day

The file must be a regular file (not a symbolic link) of at most 64 KiB,
with no other keys than these three; one that can't be read or parsed
(an unknown key or kind included) is ignored, and the scan reports it as
an error, saying why. A folder should have only one such file: if it has
more (in several trees), the scan reports it as an error, and uses the
one in a source directory (any of them, if there are several).

Only what these files declare is a folder's event. For a folder
without such a file (or with one that was ignored), Corydalis shows
whether it looks like an event, and why:

- if its pictures span more than two days, it looks like a getaway, or
  like a vacation from a week;
- otherwise, if it has at least 52 pictures (movies included), it
  looks like an occasion.

These are only hints, to find the folders worth declaring: a
`corydalis.yaml` (an event, or day-to-day) always wins.

Events are shown on the folder page (with their people and the file
that declares them; for a folder without one, the hint), summarised on
the home page (in the Events card, with a search for each kind that
folders declare), and folders can be searched by them (see the event
atoms in the [full search API](#full-search-api)); hints are not
searched. The list of the events (`/list/events`, linked from that
card as "All events", next to "All event kinds") has a row for each
event name, with the number of folders whose event has that name, and
one for the folders that declare no event. A row links to the folders
that the `event` filter finds for its name; the row of the folders
without an event links to `no:event`.

[The views of the folders](#the-folders) tell the events apart from
the other (day-to-day) folders; there, a folder that declares nothing
and looks like an event counts as one, of the kind it looks like.

To declare events, the Folder events page (from the Curate page)
lists, by year, the folders that look like an event but declare
nothing (with why), and the folders that have a `corydalis.yaml` (with
the file). A folder's event page (linked from that list and from the
details of the folder page) writes the folder's `corydalis.yaml`, to
copy and save where it shows (the path has its own copy button, and a
triple click selects just it), or to write there by pasting the shell
command it also gives (which replaces the file): over the folder's
file, if it has one (or one the last scan ignored, saying why);
otherwise in the folder's directory in a source tree, if it has one
there, or else in its main directory. It also lists the files the
folder doesn't use, as another one is, and warns of a folder with more
than one such file. It starts from that file, if any; otherwise from
what the folder looks like (an occasion if nothing), named after the
folder without the date it starts with (`2020-05-17-lake-trip` gives
`lake trip`), with everyone tagged in its pictures, the most frequent
first. Changing the kind (day-to-day included), the name or the people
changes the file as shown. Corydalis never writes the file itself; the
next scan reads it. These pages always require logging in, also on
public sites.

### Flagged images

Flagging marks an image to come back to it later, for example to edit
or to download it. An image is flagged with the button on its page, or
with `a` there or in the viewer. Flags are personal: several users can
flag the same image, and each removes only their own flag (on the
image's page or in the viewer, with `A`, or in the list).

The Flagged images page (from the Curate page) lists the images that
any user flagged, and who did. From there:

- **Download my flagged images** (or all of them) gives one zip file,
  with the images in directories named after their folders. Each image
  is there as its processed file, or as the original if it needs no
  processing (a picture without a raw file). Images with only a raw file
  or a movie are left out; the page says how many. If a picture can't be
  downloaded, for example as it was deleted since the last scan, the
  download doesn't start, and the page says which one it is.
- The text files with the **paths of the images** list the same files,
  for other programs on the server.
- **Remove all my flags** removes all of one's own flags at once, after
  the images were dealt with. This can't be undone.

A download can't be resumed, so one that breaks off has to start again.
If a zip file can't be opened, it is probably an incomplete one:
depending on how Corydalis is served, the browser may not have noticed.
The downloads have limits, see [Downloads of many
images](install.md#downloads-of-many-images) in the installation
documentation. They are not there on public sites; the page always
requires logging in.

## File-system organisation

If both the raw and processed files are stored in the same file-system
directory, then it's very easy to manage the files using a file
manager, and Corydalis has less value. It has more use when the raw
files and the jpeg outputs are tracked in completely different trees,
for example:

- raw files in `/raw` (`/year/date`)
- jpeg files in `/jpeg` (`/year/date`)

In this case, Corydalis will match a given directory across all trees
it is watching based on its name, which has to be consistent.

Which directories are tracked (as folders) is decided by their name:
a directory whose name matches the `dirregex` setting (by default,
one containing a date such as `2024-05-01`) is a folder, including
all its sub-directories; any other directory above the folders is
searched for folders in turn, and its name is ignored. So the trees
can be organised at different depths (e.g. `/year/date`,
`/year/trips/date`, or just `/date`), and they don't need to have the
same structure: `/raw/2024/2024-05-01-trip` and
`/jpeg/2024-05-01-trip` are the same folder. Files directly in the
configured directories or in the ignored directories are not used.

Folders are looked for down to a maximum depth below each configured
directory, set by the `maxfolderdepth` setting (4 by default, i.e.
`/raw/a/b/c/2024-05-01-trip` is still found); a directory at that
depth whose name doesn't match is not searched, and is listed as an
error on the status page. Directories created by other tools (e.g.
`.thumbnails`, or `@eaDir` on Synology NAS devices) can be excluded
with the `blacklisteddirs` setting, so that they are not searched.

In a given directory (that it tracks), pictures can be organised
either flat (all in that directory) or across subdirectories. If
organised in subdirectories, the only difference is that the same
structure must exist in all instances of a directory, and the relative
path will be displayed in the interface.

Symbolic links below the configured directories are not followed, and
neither are other special files (pipes, sockets or devices) used: they
are skipped and listed as errors on the status page. This applies at all
levels, including the directories above the folders; to keep pictures on
another disk, add that disk's directory to the configured source or
output directories instead. The configured directories themselves can be
symbolic links.

## Workflows

Note that no matter which of the workflows below you use, you will
need to "refresh" the internal state of Corydalis (via the Rescan
button in the navigation bar) once you add/remove/change files under
the directories it has configured. Currently it doesn't do this
automatically.

Also, you can mix-and-match the workflows at any time, of course.

### RAW-only workflow

With a pure RAW workflow, things could look like this:

- You add some RAW files to your file system in a new directory;
  rescanning will show a new folder in state 'raw'.
- You start processing the files, and creating JPEG versions; the
  folder will become 'unprocessed' after the first JPEG file.
- You finish processing, and all files have both RAW and JPEG
  versions; the folder is now 'processed'.

At any stage, you can view the files, either based on the embedded
preview in the RAW file, or on the processed JPEGs (Corydalis
automatically determines what to use).

### RAW+JPEG workflow

You shoot both RAW files (for potential further processing) and JPEG
files, since most of the time you use OOC (out-of-camera) files.

- You add the RAW and JPEG files to the file system, either in the
  same location or separate locations.
- Corydalis will show the folder directly in 'processed' state (it
  doesn't help you much here); viewing the files will always use the
  JPEG files.

### JPEG-only workflow

Let's say you only shoot JPEG, or that you have some extra JPEG-only
files (from your phone) on top of the other pictures. How to handle
these?

For this particular case, Corydalis has the concept of a 'soft
master': a JPEG file that lives in one of the directories configured
as raw sources, with no RAW file, will also be considered a
source/virtual RAW for the purposes of the workflow. So, if there's no
copy in the JPEG directories, it will consider it 'unprocessed'.

## Other folder/image states

### For folders

#### Unprocessed folders with low count of unprocessed files

Sometime after processing files and generating JPEG outputs, while
reviewing the exported files I find some that I don't like (maybe
duplicates, maybe something that later I find not needed) I just
delete the JPEG file. This means the folder is back in 'unprocessed'
state, but if the unprocessed count is very small, it's most likely to
mean that JPEG file was intentionally deleted. Either re-generate the
JPEG file or delete the RAW file.

#### Mixed folders

The opposite scenario can happen as well: after exporting, some raw
files are deleted, but the JPEG file remains on the filesystem. This
puts the folder in the 'mixed' state. The only clean action here is to
delete the JPEG file, unless one has backups and restores the raw
file.

#### Empty folders

In some cases, deletion of pictures results in folders that are empty
but still present; Corydalis will flag this case to help delete these
folders.

However, it can be the case that only files which are not pictures
(see [Folders](#folders)) exist in these folders; currently Corydalis
classifies these folders as 'empty' too, although it lists the files
on the folder page (a `type=unknown` search finds them); ideally there
would be a separate 'other' status for folders. Folders with only
movies are 'processed'.

### For files

There are two types of processed files that Corydalis treats
differently: additional copies and composite images, such as
panoramas or HDR merges.

Additional copies are simple files that share the same base name but
usually with some suffix appended (configurable); these are not
treated then as standalone files but as more outputs from the same raw
file.

#### Composite images

My usual workflow for a panorama or HDR file is as follows:

- a number of RAW files are shot;
- these are processed and then combined into a panorama;
- depending on application, either the panorama itself is stored as
  "source format" (e.g. `TIFF` file), or only directly as processed
  output (`JPEG`);

The combined file is named after the range of the files it was made
from: for raw files `dsc_001` to `dsc_009`, an intermediate
`dsc_001-009.tiff` and an output `dsc_001-009.jpeg`. Corydalis then
links this composite image to its components, the images `dsc_001` to
`dsc_009`. In both cases the components count as processed, even
those without an output of their own, as the work that remains is the
composite image's; and without the intermediate file, the output
isn't standalone: it counts as processed, as it was made from raw
files in the library.

Each file belongs to one image only, and the image page shows the link
both ways. When browsing, a composite image is shown instead of its
components that have no output of their own; they are still counted,
and listed in the list of the folder's page. A search for pictures
doesn't look at these components either: it finds the composite image
by what it has, which includes the people and keywords of its
components, and the ISO, aperture, shutter speed and focal length
that they all share. Only a search by file name or problem shows
them as they are. `role:composite` finds the composite images, and
`-role:composite` the other pictures that browsing shows. The full
rules, with examples, are in [Composite images](composite-images.md).

## Known limitations

### Names too long for the cache

Corydalis keeps its cache files (the previews, and the exif data) in
the cache directory, each named after its picture's file, with an
ending of up to about 15 bytes (e.g. `.scaled1024.jpg` for a preview,
or `.exif.json` for the exif data). Most file systems limit a file
name to 255 bytes (fewer characters for names with accents or other
non-ASCII letters, which take several bytes each), so a picture with a
long name can't have all its cache files:

- over about 240 bytes, some of its previews (the larger ones) can't
  be built, and, for raw files and movies, neither can the image they
  are shown from;
- over 245 bytes, it has no exif data either (so no date, camera, or
  other details), and each scan lists it as an error on the status
  page.

Such a picture is still listed. Renaming the file to a shorter name
fixes it.

### Transparent pictures

The previews and thumbnails are JPEG images, which can't be
transparent: the transparent areas of a picture (e.g. a PNG, WebP or
HEIC image with transparency) come out black in them, or, in a preview
of a picture that is no larger, in whatever colour the picture stores
under them. The image viewer shows the original file when asked for
its full resolution.

## Old concepts

### Outdated outputs

Previously, Corydalis tries to track "outdated" files - that is, files
that based on some heuristics were deemed to need re-processing (the
algorithm was: the processed file is older than the most recent
changes to the raw or sidecar file, modulo a configurable delta).

However, this was too unreliable. It is perfectly valid to do some
work on the source file that would update the modification time of the
source/sidecar, but which however do not influence the output file, or
not enough to warrant reprocessing. Thus, tracking a "processed" vs an
"outdated" file doesn't make sense. On top of that, in some cases,
shooting directly in RAW+JPEG sometimes results in files with
different time stamps (!), usually a one second difference; there is
an allowed delta configurable to account for this, however it's yet
another work-around for an unreliable heuristic.
