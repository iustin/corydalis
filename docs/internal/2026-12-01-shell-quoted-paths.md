# Paths quoted for a shell

Date: 2026-12-01. Status: accepted, in
[PR #140](https://github.com/iustin/corydalis/pull/140).

## Context

The pages show paths and file names so that they can be copied into
a shell (to open, move or edit the file). Most were shown in single
quotes (`quoteMarkup`), but:

- a single quote in a name wasn't escaped, so the quoted text wasn't
  one shell word, or not a complete one;
- HTML shows several spaces as one, and a tab or a newline as a
  space, and copies them the same way, so a name with two spaces in
  a row copied as another name;
- some were not quoted at all: the files of the Folder events page's
  Declared tab, the files the event page of a folder lists as ignored
  or unused, a file's name in its folder on the image page, and the
  untracked files in a folder's details.

## Decision

- `shellQuote` quotes text for a POSIX shell: always in single quotes,
  inside which only the single quote is special; it is written as
  `'\''` (end the quotes, an escaped quote, quote again).
- `quoteMarkup` shows text quoted so, in a span (`.shell-quoted`)
  whose spaces, tabs and newlines are shown, and copied, as they are
  (`white-space: pre-wrap`).
- Every path and file name of a page goes through `quoteMarkup`: the
  ones already quoted, and the four above. So do the other values on
  the settings page that were quoted (the directory regex and the
  extensions), so that quoted text looks the same everywhere.
- Left as they are: the names Corydalis gives images and folders
  (they are not file names), and the scan errors on the status page,
  whose item is a path for some errors and a name for others, and
  whose reasons mention paths within the text.

## Alternatives

**Quoting only when needed**, as `ls` does: `/pics/a.jpg` plain, and
quotes only around a name with spaces or characters a shell treats
specially. Shorter, but paths would look different depending on
their names, and quoting everything keeps a selected path one word,
whatever it holds.

**Prettier quoting of names with a single quote** (in double quotes,
escaping what is special there, or `$'...'`). More characters to
escape, or a quoting that POSIX only added in 2024 and that common
`sh` implementations (e.g. dash 0.5.12) don't support; such names are
rare, and are shown with the plain escape.

## Measurements

None. A property test reads back `shellQuote`'s output for generated
text (with quotes, backslashes, expansions, separators, spaces, tabs,
newlines and other characters) with a small unquoter of single-quoted
words, and checks that it gives the text. One more test gives `sh` a
fixed list of such texts, quoted, in a single run (in an empty
directory, which it checks stays empty), and checks that it prints
them back: the shell itself, without starting a process for each
QuickCheck case.

## Consequences

- Copying a path from a page, by selecting it or by the event page's
  button, gives one shell word for that path. A triple click selects
  just the path (quotes included) where it is alone on its line, as on
  the event page; elsewhere, it selects the text around it too.
- Users who can't see storage paths (not logged in) see a tree's label
  and a relative path instead (see `relativeStoragePath`), quoted the
  same way: one shell word, but not a path to paste.
- A name that isn't valid UTF-8 can't be shown as it is in HTML, so
  it can't be copied back from a page.
- The scan errors still show paths unquoted; quoting them would need
  the errors to keep their paths apart from the text.
