# The folders of a search: covers and a list

Date: 2026-11-29. Status: accepted, in [PR
#131](https://github.com/iustin/corydalis/pull/131).
Extended on 2026-11-30 with [the page of a
folder](#the-page-of-a-folder-2026-11-30), in [PR
#135](https://github.com/iustin/corydalis/pull/135).

## Context

A search that finds folders showed them as one table
(`/search/folders/list`): a small picture, the name, the date of the
first picture, the number of images, countries, cities and people,
sorted by date and grouped by month in the browser, with a row of
totals. The only way to see folders by their pictures was the image
grid, which shows pictures, not folders.

The table was the same for five folders and for five hundred. A
collection can have a few hundred folders in a year, most of them a
few pictures of an ordinary day, with the occasions (the
[events](2026-11-29-inferred-folder-events.md)) among them. As a
table that is a long page in which the occasions don't stand out; as
one cover per folder it would be a wall of small pictures of nothing
in particular.

The folder page is due for a redesign too, and the two pages should
look like parts of one application: not the same page, but the same
ideas in the same places.

## Decision

### One page, two views

The folders of a search are one page with two views, each with an
address of its own: the covers (`BrowseFoldersR`,
`/search/folders/covers`) and the list (`ListFoldersR`, the old
address). Both are rendered by the server from the same data
(`foldersPage` and `FolderInfo` in `Handler.List`) and start with the
same parts (`foldersHead`):

- the title and a line summing up what was found: the search, the
  number of folders, of events and of pictures, the years, the size
  on disk, and a warning for the folders with untracked files (the
  file saying what a folder is, an event or day-to-day, doesn't count
  as one);
- one bar: the tabs of the views at the left (links, which keep the
  search), and the tools at the right: a box filtering by name, the
  list's switch between the events and all the folders, a menu
  jumping to a group, and a menu leading to the pictures that the
  same search finds (disabled for a search that can only find
  folders, such as one by events).

The folder page is to get the same parts (title, summary line with
warnings, bar with tabs and tools, headers of groups, the image grid's
layout for pictures and this table's style for lists).

The view used last is kept in a cookie of its own
(`corydalis.folders-view`), set by the layout when one of the two
views is rendered, like the cookie of the image views. Everything
that leads to "the folders" without naming a view (searches that
can't find pictures, and since 2026-12-17 those about the folder as a
whole alone, see [Folders or
pictures](2026-12-17-folders-or-pictures.md); the links of other
pages; the viewer's key) asks `getFoldersRoute`, which reads it; the
covers are the default. The
cookie is separate from the image views' because the folders are on
the way to the pictures: sharing it would make a visit to the folders
change how the next search shows pictures.

### Year and month, and folding

The folders are grouped by year and month, the oldest first, the
ones without a date last (`groupFolders` in `Handler.FolderGroups`,
which is pure and has its own tests). (Since 2026-12-12, every folder
has a date, and the group without a date is gone: see [A date for
every folder](2026-12-12-folder-dates.md).)

The covers view shows a year as a header and a row per month: the
month's name and counts at the side, the covers next to it, in rows
of equal height as in the [image
grid](2026-11-28-image-grid-rows.md), but lower (a tenth of the
window's width, at most 150 pixels), each with the folder's name, the
icon of its kind if it is an event, the date and the number of
pictures below it. Only the picture and the name are the link: the
line below them is text, so that its parts can say more when pointed
at (the number says how many of the images are pictures and how many
movies). A cover's shape is its picture's, limited to
between 1:1 and 1.8:1, so that a name has room and a panorama doesn't
take a row. On a narrow screen the month's name is above its covers,
which are two per row, all of one shape (3:2).

In a year with at least 120 folders (`foldMinFolders`), the folders
that aren't events are folded: a month with two or more of them
(`foldMinDayToDay`) shows them as one item, with four of their covers
and their number, which leads to that month in the list. So such a
year shows its events and, for the rest, at most one item per month
(a month's only day-to-day folder stays a cover). A year below the
limit shows every folder: folding is for the size, not a second way
of showing folders. The folders without a date are folded like a year
of a single month.

Following the item of a month's folded folders doesn't change the
view remembered: its link has a parameter saying so (`keep-view`,
`keepViewParam`), which the layout obeys and which is not part of the
search, so the links of the page reached don't have it. The list is
where those folders are, not the view that was chosen.

A folder's name is shown without the dates it starts with
(`folderDisplayName`), as the group and the caption have the date.
This only where the first of those dates is a day of the folder's
pictures (from the first to the last): a folder named after another
date than its pictures', or one without dated pictures, keeps its
name, as the date shown next to it would say something else. A name
that is only a date is kept too. The whole name is what the filters
look at, and what pointing at a folder shows.

### Filters in the page

The page has every folder of the search, the folded ones too
(hidden), and its script filters them (`js/folders.ts`, the rules in
`js/folders-logic.ts`):

- a box filters by name: a folder matches if its name has all the
  words typed, in any order, ignoring case and accents (the names are
  compared after Unicode decomposition, without the combining marks,
  in lower case);
- in the covers view, a button per kind of folder that the search
  found (with its number of folders) limits the folders to the kinds
  pressed.

With a filter, the covers view shows the matching folders as one set
of covers in the order of their dates (which is the order they have
in the page, the folded ones in their place among the others), a bit
larger than in the month rows (13% of the window's width, at most 200
pixels), and says how many they are. The menu jumping to a group is
disabled meanwhile, as there are no groups. This is done by the style
sheet: the container gets the `flat` class,
under which the boxes of the years, months and rows are `display:
contents`, so their covers become items of the one flexible box that
the container then is; the headers, month labels and items of folded
folders are not displayed. The script only sets `hidden` on the
covers and the class on the container, and nothing is moved in the
document.

### The list

The list is the sortable table it was, in a style meant for the
lists of the other pages too (`.dtable`): pictures of one shape, a
column for the kind, the day-to-day folders as lesser rows, and on a
narrow screen three cells per row (picture, name with kind and date
below it, number of pictures). The kind can be sorted and grouped by,
but has no filter of its own below its header, and neither has the
name: the switch and the box in the bar are their filters.

Where the search found both events and other folders, a switch
chooses between the events and all the folders. It starts at the
events exactly when the covers view folds something, so that both
views of a long year start with its events. The item of a month's
folded folders leads to the list with the month in the address's
fragment (`#m2024-03`); the script then shows all the folders and
scrolls to the month. The same fragments (`#y2024`, `#undated`) serve
the menu jumping to a group, in both views. In the list, the menu
switches to all the folders only if the group has no event to scroll
to, and its items for the groups without a folder matching the name
typed are disabled.

The table's rows belong to the table's script (`js/tablesort.ts`),
which sorts, groups and filters them by re-creating the table's body.
So the folders' script doesn't hide rows: it marks the ones to leave
out with `data-excluded` and sends the table a `tablesort:refresh`
event, and the table's script treats the marked rows like filtered
ones (not shown, not counted in their group). The table's script in
turn sends a `tablesort:rendered` event each time it has made its
body, from which the folders' script counts the rows shown: so the
number it gives is right with a filter of a column set too.

The name filter applies to the folders that the switch lists; it says
how many more match among the others, with a button to list them.

## Alternatives

**The events first, then the months.** A year as two parts: all its
events as covers, then one item per month for the rest. About as
short as the month rows (see the measurements), but an event is then
away from the days around it, and the year reads as a ranking, not as
a year.

**Month by month, as sections.** A header per month, with the covers
at the image grid's height. It reads well but is half again as long,
and most of a month's section is its header and one item.

**A flat set of covers, or a table, for any number of folders.**
Neither scales to a long year (see the context); the filters still
give the flat set on request (a kind, or all the kinds).

**Filtering on the server** (a request per change, or a parameter of
the search). The folders of a search are all in the page already, as
a folded folder must be found by name too; filtering there is
immediate and needs no request. The search
language already covers what a name filter can't; the box is
labelled a filter, and filters only the names.

**Loading the folders in pages**, as the image grid does. A page of
folders is small (see the measurements), and jumping to a month, the
counts and the filters all want the whole set.

**One address, with the view as a parameter**, or a third address
that redirects to the view used last. A parameter would have to be
carried by every link and kept apart from the search's own; a
redirecting address costs a request at each use and hides which view
a link leads to. Reading the cookie where the link is made has
neither cost.

**Moving the covers in the document for the flat set.** The script
would have to put them back in their groups in order; with `display:
contents` the document stays as rendered and the two layouts are two
sets of style rules.

**A predicate given to the table's script**, instead of the attribute
and the events. It would make one script call into the other, where
an attribute on a row and events on the table share only their names.
The order of start-up still matters a little: the table's script is
set up first, so that it listens when the folders' script first asks;
rows marked before that are left out all the same.

**The buttons of the kinds in the list too.** The list has the kind
as a column, sorted and grouped like the others, and the switch for
the one question that matters there; buttons and a switch that can
contradict each other would need rules.

**Remembering the switch.** It follows from the search (whether its
folders are folded), so remembering it would make the same search
start differently from one visit to the next.

## Measurements

On a library generated for this (511 folders in three years, with
6,731 small pictures; one year with 403 folders, of which 29 events,
the other two with 46 and 62 folders; the folders named by date, most
with a name after it; the script is not in the repository), a
non-optimised build (`-O0`) at the commit "Redo the list of the
folders next to their covers", Chromium at 1440 by 900 pixels, the
server on the same machine (a virtual machine with 4 cores and 15 GB
of memory):

| Page (the year of 403 folders) | Height    | HTML   | Compressed |
| ------------------------------ | --------- | ------ | ---------- |
| covers                         | 2,796 px  | 212 kB | 22 kB      |
| list, events only              | 2,396 px  | 313 kB | 29 kB      |
| list, all folders              | 23,340 px | 313 kB | 29 kB      |

Applying a name filter in the page (setting `hidden`, the class, and
laying out again) took from 1 to 13 ms in the covers view of that
year, and up to 18 ms with all 511 folders; in the list, up to 14 ms.

Before any code, the three layouts for a long year were compared as
static mock-ups with made-up folders, of about the same numbers as
that year, at the same window size: the events first 2,837 px, month
by month as sections 3,959 px, month rows 2,681 px.

## Consequences

- The row of totals of the list is gone; the summary line has the
  numbers of folders and pictures, and the sizes.
- A link can lead to a view of the folders without that view being
  remembered (`keep-view`); the links that mean "the folders" don't
  use it.
- The name column of the list has no filter of its own below its
  header: the box in the bar replaces it. The filter is not kept when
  switching between the views.
- What these views call an event is a folder that the [folder events
  record](2026-11-29-inferred-folder-events.md) says to highlight: one
  that declares an event, or one that declares nothing and looks
  like an event, shown as the kind it looks like (`folderKind`).
  "Day-to-day" is every other folder, one declared so among them.
  Searches by events find only the declared ones, so a search by a
  kind can find fewer folders than these views show of that kind.
- The two limits of the folding are constants. If they turn out not
  to fit, they are the place to change; a setting would be the next
  step.
- The covers are previews of the browsing size (the same files as the
  image grid's first choice), loaded lazily; the hidden covers of
  folded folders are loaded only when a filter shows them. The list
  shows the same files, cropped to its pictures' shape by the style
  sheet: the small thumbnails it had are padded to a square, so they
  can't be cropped to one shape. (Changed on 2026-12-06: the list
  shows the thumbnails, no longer padded; see [Thumbnails for the
  lists of pictures](2026-12-06-table-thumbnails.md). The covers offer
  every automatic size; see [Preview sizes: a srcset everywhere, no
  browsing size](2026-12-06-preview-sizes.md).)
- The e2e library declares two of its folders as events, so that the
  kinds, the switch and the filters can be tested there.
- Other pages with a table and something to choose outside it can use
  the same attribute and event of the table's script.

## The page of a folder (2026-11-30)

The second part of the redesign, in [PR
#135](https://github.com/iustin/corydalis/pull/135): the page of one
folder gets the parts that the views of the folders have.

### Context

The page of a folder (`/folder/<name>`) was a page about the folder,
not of its pictures: ten cards (storage, event, dates, people, type,
counts, sizes, untracked files, cameras, lenses), and below them a
table of the images with a thumbnail, the name, the date, the camera,
the lens and the status. Seeing the pictures of a folder as pictures
took a search by folder in the image grid, which the page didn't
link to, and a folder with sub-folders (the days of a trip, the
parts of an occasion) showed them only as a prefix of the names.

### Decision

**Three views of one page**, each with an address of its own, as for
the folders: the grid (`FolderR`, the old address, and the default),
the list (`FolderListR`, `/folder/<name>/list`) and the details
(`FolderDetailsR`, `/folder/<name>/details`). All start with the same
parts (`folderHead` in `Handler.Folder`), which are the parts of the
folders' views (`viewsToolbar`, `jumpMenu` and the style of
`.page-head`, `.summary` and `.toolbar` are shared):

- the name between the links to the neighbouring folders, which keep
  the view shown (and drop the search, as the neighbours are those of
  the whole library; since 2026-12-13 they keep it, and lead to the
  folders that it finds: see [the folder page within a
  search](2026-12-09-search-steps.md#the-folder-page-within-a-search-2026-12-13));
- the summary line: the kind, as the views of the folders show it
  (so also for a folder that looks like an event), followed by the
  name of a declared event when it differs from the folder's (added
  after review, as otherwise the name showed only in the details);
  the days; the most frequent cities and countries, as searches; the pictures and
  sub-folders; the size; the people; and a warning for untracked
  files, which leads to them in the details. Its numbers are the
  ones the folders' views show for the folder (`folderInfo`), and the
  untracked files are counted the same way (`folderOwnUntracked`);
- the bar: the tabs at the left (the details' tab carries the number
  of untracked files), and at the right "Jump to", for the
  sub-folders of the view, and "Slideshow". The bar has no filter by
  name: a folder's pictures are told apart by looking at them, and
  the list has the table's filters for its columns, the name among
  them.

**The view used last is remembered** in a cookie
(`corydalis.folder-view`), set by the layout as for the folders, and
everything that links to "the folder" (the folders' views, the
lists of images, the viewer's way back, the image page's breadcrumb)
asks `getFolderRoute`. It is one choice per browser, not per folder.
The warning of the summary leads to the details without making them
the view remembered (`keep-view`, as for the folded folders above).

**The grid shows the whole folder at once**, in the image grid's
layout (`imageGridWith`, now `imageGrid`, and `fixAspectRatio` for
pictures of other proportions than declared), with the pictures loaded
lazily by the browser. A folder with sub-folders is a sequence of
sections, one per sub-folder, each under a header (name, days, most
frequent cities, number of pictures); the folder's own pictures are
"Top level", and a folder without sub-folders has no header at all.
The pictures are in the viewer's order, and the sub-folders in the
order of their first pictures (`groupBySubFolder`), so that the page
reads in the order in which the viewer goes through it. (Changed on
2026-12-01 to the order of their names; see "Sub-folders by name
(2026-12-01)" below.) It shows what the image grid shows: the hidden
components of composite images are left out.

**The list is the table of the images**, in the folders list's
style (`.dtable`): a picture (the browsing-size preview, shown
whole, as one looks for a particular picture; it opens the viewer;
changed on 2026-12-06 to the thumbnail, in a square box, see
[Thumbnails for the lists of pictures](2026-12-06-table-thumbnails.md)),
the name (to the image page), sub-folder (only with sub-folders;
sorted and grouped by it at first), time, camera, lens, exposure,
focal length, rating (only if any image has one) and status. It has
every image, hidden components too, as it is also where one looks
for a file. The sub-folders' column sorts them in the grid's order:
its cells carry the place of their sub-folder (`data-sort`, new in
the table's script, which so far sorted by the text it groups by).
"Jump to" scrolls to the first row of a sub-folder, wherever the
table's sorting has put it (`js/folder.ts`).

**The details are the old cards**, unchanged but for the untracked
files, which no longer list the file saying what the folder is (an
event, or day-to-day).

**The page is about the folder, whatever search led to it.** It
shows all the pictures; the search is kept by the tabs, and a
picture opens in the viewer with the search only if the search shows
it there (`searchShowsImage`), as the viewer refuses a picture that
is not among its search's results. (Since 2026-12-13 every picture
opens with the search: see [the viewer within a
search](2026-12-09-search-steps.md#the-viewer-within-a-search-2026-12-13).)

**"Slideshow" is a link** to the viewer at the first picture shown.
The viewer doesn't advance by itself; if it learns to, this is where
it starts.

### Alternatives

**One address, redirecting to the view used last.** Rejected for the
reasons given for the folders above; here the old address stays the
grid, so that old links show the pictures.

**Only the pictures that the search finds.** The folder would then
look different depending on how it was reached, with counts that
don't match the summary, and the image grid already shows the
results of a search.

**The image grid's loading by pages.** The headers, "Jump to" and
the counts want the whole folder in the page, and the page stays
small without the pictures (see the measurements): what would be
saved is markup, not pictures, which load only near the window.

**Sub-folders by name.** (Chosen after all on 2026-12-01; see
"Sub-folders by name (2026-12-01)" below.) Names sort well when they
start with a number or a date, and badly otherwise ("evening" before
"walk"); the first picture's time always tells the order of the day.
The list's column sorts them the same way, so that the two views and
the menu agree, and the folder's own pictures aren't somewhere in the
alphabet.

**Sub-folders as folded sections, or as tabs.** A folder is looked
at from its start to its end; folding hides pictures behind a click,
and "Jump to" already gives the way to a part.

**The details below the grid**, or the grid below the details as
the table was. Either the cards push the pictures down, or they are
out of reach below a long grid. As a tab they are one click away,
and the warning of the summary leads to the part that needs a look.

**Cropped pictures in the list**, as in the folders list. A cover
stands for a folder, so its shape doesn't matter; in a list of
pictures the shape is one of the things to recognise a picture by.

**A view remembered per folder.** More state for something that is
a habit of the user, not a property of the folder.

### Measurements

On two folders generated for this (one of 1,000 small pictures of
mixed proportions in ten sub-folders, one of 38 pictures in four
sub-folders and at the top level; the scripts are not in the
repository), with the build, browser window and machine of the
measurements above, at the commit "Remember the last view of a
folder". The time is the server's for the page, the median of five
requests; the pictures are those requested when the page is opened.

| Page                    | HTML     | Compressed | Time   | Height     | Pictures |
| ----------------------- | -------- | ---------- | ------ | ---------- | -------- |
| grid, 1,000 pictures    | 313 kB   | 13 kB      | 54 ms  | 121,185 px | 28       |
| list, 1,000 pictures    | 1,210 kB | 42 kB      | 178 ms | 56,691 px  | 67       |
| details, 1,000 pictures | 9 kB     | 2 kB       | 9 ms   | 900 px     | 0        |
| grid, 38 pictures       | 22 kB    | 3 kB       | 6 ms   | 5,554 px   | 26       |
| list, 38 pictures       | 58 kB    | 5 kB       | 12 ms  | 2,626 px   | 38       |

The browser had the list of 1,000 pictures ready (sorted and
grouped) about 0.6 s after asking for it, and the grid after 0.2 s.

### Consequences

- The old address of a folder now shows its pictures; the table and
  the cards are each a tab away.
- Links to a folder lead to the view used last, so two visits to the
  same link can show different views; the tabs say which.
- A folder reached from a search shows pictures that the search
  doesn't find; the image grid is the place for the results alone.
- The list's markup grows with the folder (about 1.2 kB per image
  before compression). For folders far larger than the one measured,
  the table is the first view that would need loading in parts.
- The e2e library has a folder with two sub-folders, for the
  headers, the menu and the groups.
- The table's script takes a sort value apart from a cell's text
  (`data-sort`); other tables can use it for values whose order their
  text doesn't tell.

## Sub-folders by name (2026-12-01)

A change to the page of a folder: its sub-folders are now in the
order of their names, after the folder's own pictures, instead of in
the order of their first pictures.

### Context

The order of the first pictures holds only as long as the pictures'
dates are right. Pictures without a good date of their own are
common in some sub-folders: screenshots, and pictures received from
others through messaging apps, which often lose their metadata and
then carry the day they were saved, or no date, or a date at the
start of the epoch. One such picture moves its whole sub-folder to
the start or the end of the page, away from the place its name, and
the rest of its pictures, give it. Names, on the other hand, are
chosen, and those who make sub-folders tend to name them in the order
they want (numbered, or dated).

### Decision

`groupBySubFolder` puts the folder's own pictures ("Top level")
first, then the sub-folders by name, in a natural order: the numbers
in a name compare as numbers ("day 2" before "day 10"), and the rest
ignoring case, so that "Day 2" and "day 2" are next to each other.
The pictures of each sub-folder keep the viewer's order. The grid,
the menu of the sub-folders and the list's grouping all follow it, as
before; the viewer and its slideshow don't, as they go through all
the pictures of the folder by date.

### Consequences

- A folder whose sub-folders are named without an order ("evening",
  "walk") shows them in the alphabet's order, not that of the day.
  Naming them in order is the way to change it.
- The slideshow, which starts at the first picture by date, may start
  in a sub-folder other than the first one shown.

## The cover picture (2026-12-13)

Which picture stands for a folder in its views, in [PR
#207](https://github.com/iustin/corydalis/pull/207).

### Context

A folder's picture in the folders' views (its cover, its place in a
folded month's item, and its row in the list) was the first of its
pictures by name that the search finds, else the first of all, a
viewable one preferred. Names follow a camera's counter or the time
of the picture, so this is the first picture taken: often a test
shot, or the start of the way to the place, rarely the one that shows
what the folder is about.

### Decision

The pictures that someone came back to, to rate or tag them, make
better covers. The scan already reads the signs of that, so no new
setting or metadata field is needed. They are compared in this order,
each only breaking the ties of the ones before (`coverSignals`):

1. the rating, the most direct verdict on a picture;
2. the number of people named in it;
3. the number of its keywords;
4. whether it has a title or a caption.

Pictures equal in all of these keep the order of their names, so a
folder without any of these signs keeps its cover. A rejected picture
(rated below 0, as several programs write a rejection) is tried last,
after the pictures without any sign. A hidden component is never a
candidate, as it is never shown as a cover: its composite images
stand out by their own values (which don't include the components'
ratings), whether the search finds the component or not.

`finishFolder` keeps the names of the pictures with any of the signs,
best first, at most ten of them (`pdCoverCandidates`,
`maxCoverCandidates`). A search that finds all of a folder's pictures,
the common case, only needs the first one that can be shown; a few
more make up for those that can't. A search that finds none of the ten
gets the first picture it finds by name, as before: such searches
aren't worth keeping more for. The cover is chosen as before (the
pictures the search finds first, hidden components replaced by their
composite images, a viewable picture preferred), but from the pictures
in the order of `folderCoverOrder`: the candidates, then all the
pictures by name, the rejected ones last. As the views stop at the
first picture that fits, a folder whose best picture the search finds
costs no more than before. Among the pictures the search finds, the
rejected ones are also moved last after a hidden component is replaced
by its composite images, as a component that isn't rejected can stand
for a composite image that is. (Since 2026-12-28 a search no longer
shows a composite image for a hidden component, so nothing is moved:
see the follow-up in [Composite
images](2026-11-25-composite-images.md).)

The candidates are kept as names rather than as images: the
repository cache stores the folder as it is, so a list of images
would be read back as a second copy of each. The candidates are
computed again when the cache is loaded, as all the values that
`finishFolder` derives from the pictures.

### Alternatives

- **Keeping all the pictures with a sign**: every search would get the
  best picture it finds, but the list could hold nearly all of a
  folder's pictures, at about 40 bytes each (measured on a generated
  library of 101,000 pictures, all rated: 3.8 MB more live heap, 2.6%,
  and 1.6 MB more in the cache).
- **Computing the order on each request**: it has to look at all the
  pictures of every folder shown, where the views now stop at the
  first one that fits.
- **A sum of weighted signals**: no weights are right for every
  library, and a sum is harder to predict than an order where a
  rating always wins.
- **Colour labels and picks** (such as `xmp:Label`): each program
  writes its own values with its own meaning, so they can't be read
  the same way for all.
- **Faces detected by the camera**: only some cameras record them, in
  their maker notes, and phones don't.
- **A raw picture that was processed**: a folder is often processed
  at once, so most of its pictures would have this sign, and the
  candidates of a big folder would be a list of nearly all its
  pictures.
- **A cover named in the folder's `corydalis.yaml`**: an explicit
  choice, set aside for now. That file declares the folder's event, and
  one without a `kind` declares an occasion, so a file naming only a
  cover would make the folder an event; the folder's own settings
  would rather have a file of their own. If it comes, the cover it
  names goes first in the same order.

### Consequences

- A folder's cover can change when its pictures' metadata changes, at
  the next scan.
- People and keywords count by number: a picture tagged with more of
  them wins over one with fewer, whatever they are.
- Each folder keeps at most ten candidates, each a list cell and a
  box around the bytes of its image's name (`Image` holds its name
  unboxed, so the box can't be shared): about 400 bytes per folder at
  most.
- A search that finds some of a folder's pictures but none of its
  candidates shows the first of them by name.
