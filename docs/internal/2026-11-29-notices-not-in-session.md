# Messages to the user as toasts, not in the session cookie

Date: 2026-11-29. Status: accepted, in
[PR #122](https://github.com/iustin/corydalis/pull/122). The notices
of skipped filters were removed on 2026-12-18, together with the quick
search: see [the search
language](2026-12-17-search-language.md#part-8-the-quick-search-removed-2026-12-18).

## Context

Some requests tell the user something about what they did. Before this
change, there were six such messages:

- "Rescan triggered", after the rescan button (a form post and a
  redirect back);
- the filters a quick search skipped, after its redirect to the
  results;
- "Your login has expired", when a login was found too old;
- "You are now logged in", after logging in;
- login errors (e.g. "Invalid username/password combination"), after
  yesod-auth's redirect back to the login page;
- the flag handlers' reply ("Image flagged"), for clients asking for
  HTML.

They used Yesod's `setMessage` (or `addMessage`, for the login's),
which keeps the message in the session
until a page shows it (`getMessage` in the page layout), with its kind
in a separate session key. The session is stored in the client's
encrypted cookie, so:

- every request carried the message, until it was shown;
- its size was limited by the cookie's (about 4 kB, together with the
  login and the CSRF token), so the skipped filters were capped at
  five;
- the next page to load showed it, whatever it was: e.g. a page in
  another tab;
- the kind's session key was never deleted, so a later message without
  a kind of its own (the login's) took the kind of the previous one.

The pages could already show transient notifications (toasts, see
`js/toast.ts`), used for the flag buttons' replies and to tell that the
session had expired.

## Decision

All messages are toasts, and nothing is kept in the session for a
later page. Each message reaches the page that should show it without
a throwaway value in the URL either:

- **Notices of the page.** `Utils.Notices` keeps notices for the
  request only (`addNotice`, in Yesod's per-request cache). The page
  layout writes the notices of the page being rendered into the toast
  container's `data-notices` attribute, as JSON, and `js/notices.ts`
  shows them; all four page bundles do, so the image grid now loads
  Bootstrap's toasts (only those, see `js/notify-toast.ts`). Without
  scripts, the layout shows them as alerts instead, in a `noscript`
  element.
- **Rescan triggered.** The rescan forms post with a JSON request from
  the page's script (`js/rescan.ts`), so there is no redirect: the reply
  holds the notice, and the rescan button and status link, updated in
  place right away (see the
  [live rescan status record](2026-11-29-live-rescan-status.md)). The
  page's other live parts, rendered before the rescan (the status
  page's progress, which the redirect used to reload), start following
  it too.
  Without scripts, the forms post and redirect as before, without a
  message; the rescan button shows the rescan.
- **Skipped filters.** They become part of the address of the page the
  quick search leads to, as parameters with a `skipped-` prefix: the
  first five filters' own search parameters, and the number of others
  (`skipped-more`). The page shows them as a notice, read with its
  search (`getAtomParams`). They describe the page's contents, so
  showing them again on reload or back is right. The page's links
  don't keep them, so they are shown once; the viewer's search, which
  redirects to its first image, passes them on.
- **Login expired.** The login is checked by the request (by
  `maybeAuthId`), so the expiry is a notice of that request's page. If
  the request is redirected to the login page instead (pages needing a
  login), the notice is lost; being asked to log in again says as much.
  Any request finding an expired login logs out: keeping the stale
  login in the session, so that a later page could tell, would leave
  every future reader of the session to check its age. So a request
  whose page isn't shown loses the notice: one asking for JSON (e.g.
  the viewer's, for the next image) adds none, and if it needs a login,
  its 401 reply makes the page's script tell about the expired session
  instead; others (e.g. the image grid's, for its next page) add one
  that is never seen.
- **Now logged in.** Dropped: the navigation bar shows it.
- **Login errors.** The login page is shown again as the reply to the
  failed login (overriding yesod-auth's `onErrorHtml`), with the error
  as a notice, rather than redirecting to it. Reloading that page
  submits the login form again, as for any form reply.
- **Flag replies.** The HTML reply is removed: browsers can't send PUT
  or DELETE from forms, so only the page's script reaches the flag
  handlers, and it asks for JSON. They reply with JSON to all requests.

## Alternatives

- **A notice code in the redirect's URL, removed afterwards by the
  script with `history.replaceState`.** It works for every message, but
  the address changes after the page loads, and the address shown is
  not the one served; that looks wrong. With the decision above, the
  URL only holds what describes the page.
- **A server-side store keyed by an id in the redirect's URL.** It
  allows any message, but adds state (expiry, lost on restart) and
  still puts a throwaway value in the URL.
- **A server-side session backend** (e.g. `serversession`, in the
  database). It moves the whole session, with a database write for
  each change and expiry to handle, and doesn't fix messages showing in
  another tab.
- **A separate, short-lived message cookie.** Cheap, but keeps the size
  limit and the other-tab problem.
- **The skipped filters as a list without a cap.** A word found by one
  symbol skips the twenty others that could hold it (e.g. "Spain", a
  country, skips the city, the folder, etc.), so a ten-word search could
  skip about two hundred filters: a long address, over the search's
  limit of 50 parameters. The toast shows five anyway.
- **All of Bootstrap for the image grid's toasts.** Its main bundle
  (the `bootstrap` package's entry) can't be reduced to the components
  used, so it added about 84 kB to the grid's bundle; importing only the
  toast component (`bootstrap/js/dist/toast`) adds about 21 kB. Pages
  loading all of Bootstrap keep using its main bundle, as two copies of
  the toast code would each handle the close buttons.
- **Delivering the notices as a script element** rather than an
  attribute: the JSON would need escaping for the script context (e.g.
  `</script>`), which an attribute gets from the template.

## Measurements

The image grid's bundle (`static/js/imagegrid.js`) grows from 22.6 kB
to 43.5 kB (14.1 kB compressed with `gzip -9`), with Bootstrap's toast
component; with all of Bootstrap, it was 107.5 kB (33.0 kB
compressed). Production builds (`npm run build`), from the change's
base commit db4e342.

## Consequences

- The session cookie no longer holds messages, only the login (with
  its time and generation), the CSRF token, and the page to return to
  after logging in. The page layout deletes the message keys of older
  sessions, until the next release.
- Messages disappear after a few seconds, instead of staying at the
  top of the page: 3 s, but 6 s for warnings, which can be long (e.g.
  five skipped filters); errors (`danger`) stay until closed.
- Without scripts, a page's notices are shown as alerts, but the
  rescan forms' redirect has none.
- A message for a page that redirects must be told to the next page by
  what that page is about (as for the skipped filters), or not at all.
- JSON requests don't show the notices added while handling them,
  unless their reply carries them (as the rescan's does).
