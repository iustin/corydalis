# Agent instructions

Corydalis is a Yesod web app with two separate codebases. Use the matching
toolchain for each; do not mix them.

## Layout

- Haskell (Yesod backend): `src/`, `app/`, `test/`, `templates/`,
  `package.yaml`, `stack.yaml`
- TypeScript (frontend): `js/`, `package.json`, bundled with esbuild into
  `static/`, as are the style sheets (`css/`, importing Bootstrap and Font
  Awesome)

## Haskell

Stack is the build tool. After Haskell changes:

- Run tests with `make test`; `exiftool`, ImageMagick (`convert`),
  `ffmpeg` and `unzip` must be installed, as some tests run them (they
  fail, rather than being skipped, if they are missing); ImageMagick
  must also read and write HEIC images (on recent Debian/Ubuntu
  releases, the `libheif-plugin-libde265` and `libheif-plugin-x265`
  packages)
- Obtain coverage with `make coverage-hs` (`make coverage` covers both
  codebases)
- Lint with `make lint`

When bumping the Stack resolver (`stack.yaml`) to an LTS with a new GHC
major version, also raise the `base` lower bound in `package.yaml` to the
`base` version of that GHC (`stack exec -- ghc-pkg field base version`):
only the snapshot is built and tested, so the bound should not claim
support for older compilers.

Add tests for any new Haskell code. Specs live under `test/` and are
discovered by hspec (`test/Spec.hs`). Mirror the module path (e.g.
`src/Repository/Scan.hs` → `test/Repository/ScanSpec.hs`).

In general, do not use time-based tests (via `threadDelay`) for checking
behaviour; try to use synchronisation primitives instead.

## TypeScript

npm is the frontend toolchain (`package.json`, `js/tsconfig.json`).

- Type-check: `npm run type-check-oneshot`
- Lint and unit tests: `npm test` (oxlint on `js/` and `build/`,
  configured in `.oxlintrc.json` with type-aware rules and
  type-checking enabled, then `node:test` tests for `js/*.test.ts` and
  `build/*.test.js`, run directly by Node, which strips the TypeScript
  types; imports from TypeScript tests need explicit `.ts` extensions)
- Node.js version: as in `.node-version` (also used by CI)
- Build: `npm run build`
- Coverage: `npm run coverage` (`c8`, configured in `.c8rc.json` to
  cover `js/`; also lists the modules no test loads, at 0%), with an
  lcov report in `coverage/ts/` (the Haskell one is in `coverage/hs/`)

Add tests for any new TypeScript code as well.

## End-to-end tests

`make e2e` builds the server, starts it with a generated library, and
runs the Playwright tests in `e2e/tests/` against it in Chromium (see
`e2e/README.md`, which also says what belongs in e2e tests rather than
in the unit tests). The tests are type-checked by
`npm run type-check-oneshot`.

## Static files

The server serves the files in `static/` (embedded in the binary in
production builds, see "Static files" in `docs/devel.md`), which are
all written by esbuild (`esbuild.js`): the bundles, and files copied
as they are, such as `manifest.json`. Don't add files to `static/`
directly. JavaScript and CSS libraries are imported by our code
(`js/`, `css/bundle.css`) and bundled by esbuild. `make check-static`
(run by CI, `make release` and `make dist`, after `make bootstrap`)
fails on unused files.

## Documentation

User documentation lives in `docs/`. If a change is user-visible, remind the
user to update the documentation.

Installation and deployment instructions are in `docs/install.md`; update it
when changing the external tools the application needs at runtime (e.g.
ImageMagick, exiftool, ffmpeg), the settings related to serving (HTTPS, Unix
socket, reverse proxies), or the security headers the application sends.

Design decisions (why the code is the way it is, the alternatives and
what was measured) are recorded in `docs/internal/`; see
`docs/internal/index.md` for the format. Write one record per topic,
not per change: a follow-up change on the same topic, even a small
one, extends the existing record instead of adding a file. List a new
record in `docs/internal/index.md` and in the `nav` of `mkdocs.yml`
(under "Development", "Internal notes", so that the records don't fill
the navigation of the other pages).

Records are for designs: a data format, the structure of the code, or
an approach that later work has to follow (such as how strictness is
tested). A bug fix, test change or speed-up that sets no such rule is
explained by a code comment and its commit message, even when it was
measured and had alternatives; it gets no record of its own.

The change log is in `CHANGELOG.md` at the root of the repository,
usually with a `vNext` section; see the file for the structure of the
entries. It is for the people who run, package or build Corydalis, not
a log of the commits. Add or update an entry only for a change they
would notice or must act on: new or changed behaviour, a bug they could
have hit, or a setting, address, file, cache format, dependency or
build step that changes. Leave out:

- wording and label changes in the pages (such as how a search is
  described, or a chart's caption), also when they fix a wrong label;
- code moves, module splits, renames of functions, types or fields,
  and refactors with no effect outside the code;
- tests and test coverage;
- cosmetic details inside a larger entry: describe the feature, not
  every pixel;
- bugs in code that the same `vNext` replaces.

Write each entry the way you would tell someone who runs Corydalis what
is new: one to three plain, full sentences that say what changed and
what it means for them. Keep the articles and verbs ("the libraries
were dropped", not "libraries dropped"); no telegraphic notes. Within
an entry, also leave out:

- how it used to work, how it works inside, and why, beyond a short
  clause;
- measurements: at most one headline number per entry;
- a tour of a new feature's pages and buttons, which belongs in the
  user manual (the entry can point to it);
- edge cases and limits, unless the reader has to act on them;
- the same note in several entries (such as "the first start scans
  again"): say it once, under "Upgrading".

"Upgrading" holds what the reader must do, one bullet per action, with
the setting or command to use, and what to expect on the first start
after upgrading (such as a full scan). Small fixes go together into one
"Smaller fixes" bullet. When a later change touches a feature that
already has a `vNext` entry, rewrite that entry rather than adding
another one, and keep it about as short as it was.

"Internal changes" is for what affects contributors or packagers (the
build, the tools it needs, a check that can now fail), not for
describing the code. When in doubt, leave the entry out, and mention
the change in the pull request's description instead.

## General

Add tests for any new code, regardless of language.

Test error messages by their properties (e.g. that they name the
setting and the offending value), not by their exact wording, so that
rewording a message doesn't break the tests.

Check that each new test can fail: break the code it covers on purpose
(flip a condition, drop a case), check that the test catches it, then
restore the code and check with `git diff` that the break is gone. For
a bug fix, run the new test against the code before the fix. Watch for
tests that pass either way: an expected value that the broken code
also returns, or text that also appears elsewhere on the page.

When a QuickCheck property gets a generator of hand-picked inputs
(near misses, collisions), keep testing it with a general generator
too (the type's `Arbitrary` instance, or a general `gen...` function;
write one if there is none). If the property doesn't hold for all
generated values, fix the property or the code; don't restrict the
generator to the values where it holds.

Every source file (Haskell under `src/`, `test/` and `app/`, TypeScript
under `js/`, including tests and small entry points) starts with the AGPL
copyright header, with `Copyright (C) 2013 Iustin Pop` as in all existing
files: the year is the project's start, not the file's creation. Copy it
from an existing file of the same language (e.g. `src/Pics.hs` or
`js/viewer.ts`), and keep it when rewriting a file. `test/CopyrightSpec.hs`
checks this.

## Conventions

### Names

Keep names well apart, so that they can't be confused: no two routes,
handlers or functions whose names differ by a letter or two (e.g. a
new `CurateEventR` next to the existing `CurateEventsR`), and no new
modules with a generic last component (`Types`, `Stats`, `Cache`) or
one that another module already uses. Some existing modules predate
this rule (e.g. `Types`, or `Settings` next to `Handler.Settings`);
don't rename them unless asked.

### Commits

Each commit does one thing, and builds and passes the tests on its
own. Preparatory changes go in commits of their own, before the change
that needs them: when a feature needs a helper that lives in another
handler, first move the helper to a shared module, with no change in
behaviour, then add the feature in a commit that uses it. The same
goes for renames, reformatting and other cleanups the feature needs,
so that a feature's commit is only about that feature; unrelated
cleanups belong in a separate change. If the need shows up only after
the feature is written, still order the commits so that the move comes
first.

A large feature (more than a few hundred changed lines) is split along its
layers, each a commit that builds and passes the tests on its own: first
the new types and hooks, with no change in behaviour (such as a new field
that every case leaves empty); then the logic, with its unit tests, still
unused by the pages; then the pages (handlers, templates, styles) with
their tests, the manual and the changelog. Each commit should read as one
kind of change. A design record goes with the logic it describes.

### Development builds

The `dev` flag is on by default, and the executables are deliberately
not buildable with it or with `library-only` (`buildable: false` in
`package.yaml`): such a build lets anyone log in under any user name,
so it must never reach production. Don't change that; build the
executables with `--flag corydalis:-dev`, as `make release` does (see
`docs/internal/2025-09-26-dev-flag-executables.md`).

### Public repository

The repository is public. Commit messages, documentation, design
records, code comments and test data must not describe anyone's own
photo library (its size, counts, places, people or shooting habits).
Give the motivation for a change in general terms, and take any
numbers from test or generated data, saying so; a design record's
measurements name such data, not a personal library.

### Prose

Markdown files and comments are hard-wrapped. After editing a wrapped
paragraph, re-wrap the whole paragraph to the width of the surrounding
text, so that no overlong line or short stub is left behind; leave
alone lines that can't be broken, such as long links and tables.
