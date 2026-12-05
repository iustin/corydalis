# Container images built from signed release tags

Date: 2026-12-04. Status: accepted.

## Context

Corydalis is installed by building it from source (with Stack and
Node.js), then installing ImageMagick, exiftool and ffmpeg, the
ImageMagick policy, a systemd unit and a reverse proxy. Since the
static files are embedded in the binary (see
[the static files record](2026-11-24-static-files.md)), the binary,
its settings and the external tools are all a server needs: a
container image can hold all but the settings and the data, and
replace most of these steps with a pull.

The external tools parse untrusted files, so an image is only useful
if it gets their security updates promptly; and as the image is what
users run, it should be built from the same reviewed source as the
release, not from whatever a branch holds.

## Decision

- Two images on the GitHub container registry,
  `ghcr.io/iustin/corydalis` and `ghcr.io/iustin/corydalis-public`
  (the `public-site` build), each tagged with the release's version
  without the `v` (e.g. `2026.50.0`), plus `latest` for the newest
  release. No dated or per-commit tags.
- Base `debian:trixie-slim`, with the tools from Debian (ImageMagick
  7, `libheif-plugin-libde265` for HEIC, exiftool, ffmpeg) and `tini`
  as PID 1, to reap the tools' orphaned children. The image's
  packages are upgraded at build time.
- The binaries are built in the same workflow run, in a
  `debian:trixie` job container (so they link against the libraries
  the image has), with a new Makefile target, `image-release`: a
  clean build without lint and documentation (hlint is about as
  expensive to build as Corydalis's own dependencies, and both are
  checked by the release builds a tag must pass). Both variants are
  built in one job, in turn, so the second only rebuilds Corydalis.
  There is no Stack cache: each binaries build starts from scratch.
  The images are also built in one job, in turn, with the binaries
  copied last in the Dockerfile: the second image reuses the first
  one's cached layers, so the two share all their layers but the
  binaries' (stored and downloaded once, with the same packages).
- The workflow (`.github/workflows/images.yml`) is separate from the
  push and pull request workflows, and never runs for branch pushes or
  pull requests. It runs when a release tag is pushed, weekly for the
  newest release tag (picking up Debian's updates), and manually: from
  the default branch, for a release tag or, as `test-<branch>` images,
  a branch; from another branch, only for that branch, as a test image
  (to test a change to the workflow before merging it). Only plain
  version tags (`vYEAR.WEEK.N`) are release tags: a pre-release tag
  such as `v2026.50.0-rc1`, which Git sorts above `v2026.50.0`, would
  otherwise take `latest`. It doesn't wait for the tag's release
  builds: the "Version tags" ruleset only lets a tag be pushed on a
  commit whose release builds passed.
- Before building a tag, the workflow checks that it is annotated,
  that its tag object names it (not an older release's object pushed
  under a new name), and that `git verify-tag` accepts its signature
  with the release key, kept in `.github/keys/release-signing.asc`,
  whose primary key fingerprint is pinned in the workflow. For a
  pushed tag, the workflow, the fingerprint and the key are those of
  the tagged commit; weekly and for manual runs (which only build a
  tag when started from the default branch), those of the default
  branch.
- The images run as user 10001 in `/srv/corydalis`, with volumes for
  `config/` (settings and session key), `db/` and `cache/`, and the
  pictures mounted read-only at `/pictures/src` and `/pictures/out`.
  They work with a read-only root filesystem, no capabilities and no
  network (with a Unix socket).
- Rootless Podman, with a Quadlet file, is documented first, Docker
  with a Compose file second; the samples live in a new `examples/`
  directory, with the systemd unit moved there from `config/`, and
  `examples/settings.container.yml`, a full copy of the sample
  settings with the container-specific values marked.
- Each image gets a build provenance attestation, GitHub's, which is
  signed with the workflow's identity; BuildKit's own provenance
  record, which is unsigned, is turned off. The image is built from
  the digest its base image's tag points to when the build starts,
  and labelled with it (`org.opencontainers.image.base.digest`), so
  the attestation covers the base image too.

## Alternatives

- **An Ubuntu base**, matching the GitHub runners: ImageMagick,
  ffmpeg and libheif are in Ubuntu's universe component, whose
  security fixes are published for Ubuntu Pro subscribers only
  (e.g. USN-8810-1), so an image built from the public archive would
  miss them. Debian's security archive covers them.
- **Copying the release builds' binaries** (the assets of the GitHub
  release): no second build, but the image would then trust whatever
  was uploaded as an asset; building from the verified tag in the
  same run keeps the chain from signed source to image short. The
  build is also not long enough (see below) to be worth avoiding.
- **A multi-stage Dockerfile** building the binaries itself: the
  build would need the Haskell and Node.js toolchains inside
  `docker build`, without the runner's tooling, and both variants
  would rebuild everything; building in a job container and copying
  the binaries keeps the Dockerfile small and the build shared.
- **Docker Hub**: needs a separate account and token, and has pull
  rate limits; the GitHub registry works with the workflow's own
  token and sits next to the source.
- **Running after the release builds** (a `workflow_run` trigger on
  "Release builds"): GitHub would then always run the workflow and
  read the key from the default branch, so a tag couldn't bring its
  own checks. But such a run has the repository's privileges while
  building code from the run that triggered it, which can be any
  run of "Release builds", the pattern CodeQL flags as checking out
  untrusted code in a privileged context; the checks made it safe,
  but only by reasoning CodeQL can't follow. A tag push builds only
  the code that started the run, and anyone who can push a tag with
  other checks could change the default branch too.
- **Building on pushes to the main branch**: unreleased code would be
  published as an image that users might run; a manual run can still
  build a `test-` image from a branch.
- **Rebuilding every release weekly**: only the newest release is
  supported, so only its images are rebuilt; older images stay as
  they were.

## Measurements

Measured in this sandbox (4 cores), in a `debian:trixie` container,
from the source of this change, with an empty Stack root:

- the first variant (dependencies and Corydalis) took about 14
  minutes, the second (only Corydalis rebuilt) about 2;
- the resulting image was about 1.1 GB on disk and 290 MB compressed,
  built on `debian:trixie` (Docker Hub's rate limit refused
  `debian:trixie-slim` during the tests); the slim base is somewhat
  smaller.

The images were run with a read-only root filesystem and all
capabilities dropped, with test pictures (JPEG, HEIC and a movie):
the policy check, a scan, previews, movie frames, `db-util`, login,
and the Unix socket with no network all worked. Rootless Podman
wasn't available for the tests.

## Consequences

- Users can run a release with a pull, and get the tools' security
  updates by pulling again (or with Podman's auto-update); the
  weekly rebuilds mean a `latest` or version tag moves without a new
  release.
- The first images are those of the first release made after this
  change; older tags have no Dockerfile, and the workflow skips them.
- A release now also needs the tag to be signed with the pinned key;
  a new release key means updating both the key file and the
  fingerprint in the workflow.
- The release and image builds use different Debian/Ubuntu versions,
  so a dependency that builds on one may fail on the other; the image
  workflow's failure shows it.
- Changes to paths or defaults in `config/settings.yml.sample` should
  be mirrored in `examples/settings.container.yml`.
