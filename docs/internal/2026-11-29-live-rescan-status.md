# Following a rescan without reloading pages

Date: 2026-11-29. Status: accepted, in
[PR #120](https://github.com/iustin/corydalis/pull/120).

## Context

A rescan goes through several phases (preparing, scanning, rendering,
cleaning), and can take minutes on a large library. Before this
change, the pages showed it only as they were when loaded. The status
page's progress bars and counts didn't move until it was reloaded. A
banner at the top of every page said that a scan was in progress, but
only while scanning, not while rendering or cleaning.

Most pages are reloaded often (each search, folder or browse step is a
new page), so what they show is current enough. Two cases aren't:

- the status page, which people open to watch a rescan;
- the image viewer, which moves between images without reloading its
  page, so a rescan that starts after it was opened never shows up.

## Decision

The server renders the parts that change, and the pages poll for them
while a rescan is in progress:

- An element that changes has a `data-live-url` (where to ask for its
  new rendering) and a `data-active` (whether it still changes).
  `js/live-update.ts` asks that URL every few seconds (see below) while
  the part is active, and replaces the part's contents with the HTML from the
  `{html, active}` reply. It stops once a reply says the part no longer
  changes.
- The status page's cards are one such part (`/status/live`).
- The navigation bar's rescan button and status link are another
  (`/status/rescan`), on all pages, for logged in users. While a rescan
  runs, the button spins and says the phase and the overall percent
  (e.g. "Scanning 18%"). The status icon follows too, so once the
  rescan is done it tells a finished rescan from a failed one. This
  replaces the banner. A failed scan still shows its alert at the top
  of the pages loaded after it.
- The viewer gets the navigation bar's part with each image's
  information, which it asks for at each move anyway. So a rescan
  that started after the viewer was opened shows up at the next move,
  and is then polled for like on the other pages.
- The overall percent has one definition, `overallPercent` in
  `Repository.State`, used by the status page and the button: the
  phases share 0-100% (preparing 5%, scanning 10-50%, rendering
  50-90%, cleaning 90-100%). The rendering has two passes, which share
  its part: the check of which previews are stale (50-55%), then the
  building of those (55-90%), which takes far longer as soon as a fair
  part of the previews is stale (with none rendered yet, days for a
  large library). At first only the builds counted, so
  with the previews up to date (the usual case, where the check is
  most of the rendering) the percent stayed at 50% for the whole
  rendering; this was fixed right after the first version.

Details that follow from the above:

- The wait between requests follows how fast the server answers (an
  idea of Iustin Pop's): 2 seconds before the first one, then 10 times
  the server's latency, as measured by the page (from sending a request
  to getting its reply, so including the server's work to render the
  part), between 0.5 and 10 seconds. Each new latency is averaged with
  the previous one, so that a single slow reply doesn't swing the wait;
  it is first capped at 1 second (the latency giving the longest
  wait), so that a stalled request (e.g. under way while the device
  slept) doesn't keep the wait at its longest for many updates after
  the server is fast again.
  A fast server is asked more often, which shows the counts (e.g. of
  files processed) more smoothly, and a slow or busy one (e.g. by the
  rescan itself) less often, so the pages back off when the server
  has the least time for them. A request is only sent once the reply
  to the previous one has been handled, so requests never pile up.
- Polling pauses while the page is hidden. After a failed request it
  waits longer each time, up to a minute. It stops on an expired
  session, and says so once per page, or again if the session expires
  once more after a successful reply.
- A part whose HTML didn't change isn't replaced. Replacing restarts
  the spinning icon's animation, and loses a hovered tooltip or the
  keyboard focus.
- The rescan button submits its form (`#rescan-form`, which holds the
  CSRF token) through the `form` attribute, from outside it. So the
  updated part holds no token.

## Alternatives

- **JSON data, rendered by the browser.** The server would send the
  phase, the counts and the percentages, and TypeScript would build
  the cards and the button. This means two renderings of the same
  thing (Hamlet for the first page load, TypeScript for the updates),
  which drift apart. Rendering on the server keeps the formatting in
  one place, at the cost of a few kilobytes per reply.
- **Server-sent events or WebSockets.** Updates would arrive as they
  happen, with no polling. But they need a long-lived connection per
  page, through the reverse proxy, with reconnection handling and
  per-connection server state. A rescan's progress changes slowly
  enough that a request every few seconds is just as useful, and plain
  requests go through the same authentication and error handling as
  the rest of the site.
- **A fixed wait between requests** (2 seconds, as first written). It
  is too short for a slow server, which spends a good part of its time
  answering, and too long for a fast one, which could show the counts
  more smoothly at little cost.
- **A background poll on all pages, also when idle.** This would show
  a rescan started after a page was loaded on any page. But apart from
  the viewer, pages are reloaded often enough that this adds a steady
  stream of requests for little gain. The viewer gets the same effect
  from the requests it already makes.
- **Keeping the banner, updated in place.** A page-wide banner moves
  the page down when it appears, and it overlapped the viewer's image.
  The button shows the same information in space it already has.
- **A separate rescan overlay in the viewer.** It was built (a small
  pill with the phase and percent, also shown in full screen) and then
  set aside: with the rescan button following the rescan, the pill
  showed nothing new. It may come back with a redesign of the viewer's
  overlays.
- **Separate parts for the button and the status icon.** This would
  keep the button inside its form, but would double the polling
  requests for what is one piece of information.

## Measurements

None in numbers. The behaviour was checked against a real rescan of
the end-to-end test library, with an empty cache so that the rescan
took about 12 seconds (Chromium through Playwright, non-dev build at
-O0):

- the status page moved through the phases with no navigation;
- on another page, the button went from "Preparing 5%" through
  "Scanning 47%" and "Rendering 60-89%" back to "Rescan". The status
  icon went from the hourglass to the check, then the double check;
- a viewer opened before the rescan picked it up at its next image,
  and followed it to the end;
- there were no console errors.

## Consequences

- While a rescan runs, each open page polls one part (the status page
  two: its cards and the navigation bar), every 0.5 to 10 seconds
  depending on the server's latency. Idle pages, and anonymous
  visitors, make no extra requests.
- A rescan that fails is shown live by the status page's cards (the
  repository status card says the scan failed, with its error) and by
  the navigation bar's status icon. The alert at the top of the pages
  only shows on pages loaded after the failure.
- The spinning icon restarts whenever the label changes (e.g. from
  "Rendering 60%" to "Rendering 61%"), which is a small visual jump.
- A new part that should follow a rescan only needs a route that
  returns `liveUpdate`'s reply, and the two data attributes.
