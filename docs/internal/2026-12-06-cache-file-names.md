# Cache file names, the cache lock, and renaming the cache

Date: 2026-12-06. Status: accepted.

## Context

Each picture's cache files (its previews, the image extracted from a
raw file or the first frame of a movie, and its exif data, raw and
binary) are in the cache directory, at the picture's absolute path
followed by a dash and a suffix: `photo.jpg-1024`, `photo.jpg-64`,
`photo.jpg-exif`, `photo.jpg-bexif`, `photo.nef-embedded2`. The cache
cleanup keeps the files whose path is exactly a library file's,
followed by a suffix in use, and deletes the others.

The names said neither what a file holds nor its format: the format
of a preview followed from its size (a PNG thumbnail up to the
`thumbnailsize` setting, a JPEG above it), and the type it was served
with too. Changing a format (planned: JPEG thumbnails) would have
served the cached PNG files under the new type, as their names and
freshness wouldn't change; `embedded2` was such a change, done by
hand.

Two other problems surfaced while looking at the names:

- Nothing stopped two instances from using the same cache directory.
  Each one empties the cache's temporary directory at startup, under
  the other one's writes, and each one's cleanup deletes the previews
  of the sizes only the other uses.
- A picture whose name, with the longest suffix, is over the file
  system's limit (255 bytes) can't have cache files. The scan reads
  and writes the exif caches, and the error (which GHC reports as an
  invalid argument) stopped the whole scan.

## Decision

- A cache file's name is the picture's name, a dot, and an ending
  naming what the file holds, then its format as an extension
  (`cachedBasename`): `photo.jpg.scaled1024.jpg` and
  `photo.jpg.thumb64.png` for the previews (a thumbnail up to the
  thumbnail size, a scaled preview above, decided in one place,
  `previewFormatFor`, for the name and the build),
  `photo.jpg.exif.json` and `photo.jpg.exif.bin`, and
  `photo.nef.viewable.jpg` for the extracted images and frames. A
  change of format changes the name, so the old files are never served
  as the new format, and the cleanup deletes them. The repository
  cache, at the root of the cache directory, follows the same rule:
  `repository.bin` (was `repo-cache`), the whole word, as `repo.bin`
  reads as cryptic.
- The longest ending with the sample settings, `.scaled7680.jpg`, is
  15 bytes, so a picture's name can be up to 240 bytes. A longer name
  is a known limitation (see the manual): over 240 bytes, the larger
  previews (and for raw files and movies, the viewable version) can't
  be built, and fail as image errors, before any tool runs
  (`writeViaTempFile` checks the name first); over 245 bytes, the raw exif
  cache's name (`.exif.json`, the longer exif ending) doesn't fit
  either, and the picture is listed with no exif data at all, which
  each scan reports as an error of that file; the scan goes on. The
  exif caches are read and written through `ifNameFits`, which turns
  `ENAMETOOLONG` (checked by its errno) into a result of its own: the
  file gets no exif data, isn't given to exiftool, and is reported.
- The server takes a lock on `CACHEDIR/.lock` at startup, before
  emptying the temporary directory, and refuses to start if another
  process holds it; it is released when the server stops, or by the
  system when the process ends. The lock is
  `GHC.IO.Handle.Lock.hTryLock`, an open file description lock where
  the system has them (`flock` otherwise). The `scanner` tool and
  `db-util rename-cache` take it too. Applications that end within
  the process release it (`shutdownApp`): the tests', the GHCi
  helpers', and DevelMain's before it starts the next one; so does a
  foundation that fails to build after taking it. Any other error
  (e.g. a cache directory the user can't write, or a lock file of
  another user) refuses the start too, with the lock file's path.
- The cache files are compared with each other by their modification
  times, which Corydalis sets by writing them: the previews of a raw
  file or a movie with the extracted image, the binary exif cache with
  the raw one. The files they are built from (pictures, movies) are
  still compared by the later of their modification and status-change
  times, as a picture moved in place can keep an older modification
  time. Renaming a cache file changes its status-change time, which
  would otherwise make everything built from it stale.
- Upgrading renames the files with the old names with
  `db-util rename-cache`, run with the server stopped (it takes the
  lock). It looks only at the names: the ending after a name's last
  dash (`exif`, `bexif`, `embedded2`, or any number, a preview's
  size, configured or not) becomes the current one, and the
  repository cache is renamed; the other files at the root of the
  cache directory, the temporary directory, links, special files, and
  the images extracted before `embedded2` are left alone. A
  file whose new name is taken, or too long, is left alone and
  reported; only failed renames and unreadable directories make it
  exit with an error. A missing cache directory is an error (a
  mistyped setting or a missing volume would otherwise look like an
  empty cache). `--dry-run` lists the renames, and doesn't take the
  lock. Without the rename, the cleanup deletes the old files, and
  they are built again.

## Alternatives

- **Keeping the dash, with an extension** (`photo.jpg-1024.jpg`): the
  dash before a bare word reads as part of the picture's name, and
  the suffixes stay inconsistent with the extensions; the dot makes
  the ending one more extension.
- **A directory per picture** (`photo.jpg/1024.jpg`): doubles the
  number of directories in the cache, and the cleanup would have to
  handle directories of pictures that are gone.
- **Hashed names**, so that any name fits: the cache would no longer
  be readable by hand (which file belongs to which picture), for a
  case that is rare; too-long names are reported instead.
- **Reading the exif data without caching it** for a too-long name:
  it would run exiftool on that file at each scan, which the reports
  already ask to fix by renaming the file.
- **Renaming in the server**, during the cleanup: the server would
  carry migration code for every past name, and the rename would
  race with the server's own use of the cache. A separate step, under
  the same lock, keeps the server to the current names; skipping it
  costs one rebuild.
- **A separate executable for the rename**: `db-util` is already a
  release binary, in the release builds and the container images, and
  only the subcommand that touches the cache takes the lock (the user
  commands don't, and the rename opens no database).
- **A PID file**, or no lock: a PID file left by a crash has to be
  removed by hand, or checked for a live process (unreliable across
  containers); the lock is released by the system. A plain `fcntl`
  lock is lost when the process closes any descriptor of the file,
  which an open file description lock isn't.

## Measurements

None: the decisions are about names and correctness. The name budget
is computed from the endings: 255 bytes, less the longest configured
ending (15 bytes for 7680 pixels).

## Consequences

- An upgrade to these names either runs `db-util rename-cache` with
  the server stopped, or rebuilds the cache (the changelog says so).
  With automatic container updates, the new version starts before the
  rename can run.
- A future change of a cache file's format or content gives it a new
  ending; the cleanup deletes the files with the old one, and the
  rename tool's list of old endings grows only if a rename is worth
  it.
- A second server, scanner or rename on the same cache directory
  refuses to start, with a message naming the lock file. Tests that
  build several applications on one cache directory must shut the
  first one down.
