# Downloading the flagged images

Date: 2026-12-25. Status: accepted.

## Context

A user can flag images, and the list of the flagged images is there to
do something with them. Getting them as files was one of the uses it
was meant for, but the page only had a text file with their paths,
which is of use on the server alone. A browser downloads one file at a
time, so many images need to be packed in one.

A library can have pictures worth many gigabytes, so a download of a
few hundred of them must not fill the memory or the disk of the
server, and shouldn't take it over for the other users.

The flags belonged to the site: an image was flagged or not, whoever
did it. With several users, each of them would have had to download,
or clean up, what the others had flagged.

## Decision

**Personal flags.** An image can be flagged by each user, and only
that user can remove the flag. The page shows the images flagged by
anybody, once each, and what can be done with all of them (the
download, the list of paths) can be done with one's own only, or with
those of all users. A single button removes all of one's own flags, as
the end of a round of work.

**One zip file, written while it is sent.** It has the processed
file of each image, the one that the viewer shows, under the folder's
name. Nothing is stored on the server, and only one picture file is open
at a time. The files are not compressed, as processed pictures hardly
get smaller. `PictureArchive` makes it, with the `zip-writer` library
for the format.

**Check everything first.** Once the first byte is sent, a problem can
only break off the download, with no way to say why. So before that,
each file is opened, with the same checks as when it is served on its
own, its name is checked to be one that a zip can hold, and the sizes
are added up. If anything is wrong, there is no download, and the
flagged images page is shown again with the reason and the name of the
first such picture. It isn't just left out, as that would hardly be
noticed among hundreds. The images known to have no processed file are
left out, and the page says how many before the download.

**Limits.** `download-size-limit` is the largest total size of the
files, 10 GiB by default, and 0 turns the downloads off.
`download-slots` is how many can run at once, 2 by default. Another one
is refused rather than kept waiting, as a browser would show nothing
meanwhile. The slot belongs to the request, so it is free again however
the request ends. On a site built with the `public-site` flag, the
downloads don't exist, for users who are logged in too.

**A form with a button.** The download is a POST with the CSRF token,
so that neither a link on another site nor a browser that loads links
ahead can start one.

## Alternatives

- A zip made in a temporary file first. A problem would be found
  before the first byte, and the download could be resumed, but it
  needs as much free disk as the largest download, for each of them,
  and the user waits for all of it before the download starts.
- The `zip-stream` library. It has had no release since 2022, has
  hardly any tests, and writes wrong dates for years that a zip can't
  hold. An external program (`bsdtar`) also works, but it ends the zip
  as a complete one, without the file, if a file is missing. The zips
  needed here use a small part of the format, which `zip-writer` does
  and nothing else.
- Telling the browser the size in advance, for its progress bar. The
  size of the zip can be computed from the sizes of the files, but the
  reply is then broken if a file changes before its turn comes.
  Without it, the zip has whatever the file holds at that moment.
- Replacing the characters that a zip can't hold in a name (such as a
  backslash). The names would no longer be those of the library, and
  two could become the same.
- Collections of images, with names, in place of the flags. They would
  separate the images to download from those to edit or to delete, but
  need more thought about how they are used, and the download doesn't
  depend on it.

## Consequences

- The flags of a user who no longer exists, or doesn't come back, can
  only be removed from the database.
- A download that breaks off can't be resumed. When Corydalis serves
  HTTPS itself, with HTTP/2, the browser even shows the broken file as
  complete: the version of the `http2` library in use ends the reply
  in the normal way. Its end is missing, so programs refuse to open
  it. A fixed version of the library exists, but not yet for the web
  server that uses it.
- Over HTTP/2, the same library also ends a reply that takes longer
  than the server's timeout, about a minute, even if the data flows
  well (fixed in its version 5.4.8). Corydalis pauses that timeout for
  every request, as movies and large images had the same problem.
- A download that breaks off is logged with the user, and with the
  reason if it was a file that couldn't be read.
- Some proxies store a reply that the client reads slowly. The header
  `X-Accel-Buffering: no` keeps nginx from doing so; for others it is
  a matter of their configuration.
- The images page and the viewer are not affected by a download, other
  than by the use of the disk and the network.
