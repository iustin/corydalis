# Container image for Corydalis.
#
# The binaries are not built here: they are copied from $DIST, built
# beforehand on the same Debian release (see "image-release" in the
# Makefile, and .github/workflows/images.yml). Build with, e.g.:
#
#   docker build -t corydalis .
#   docker build --build-arg DIST=dist-public -t corydalis-public .
#
# See "Running in a container" in the installation documentation, and
# the files in examples/.
#
# The workflow reads this default (so keep the line as it is), and
# builds from the digest it points to then, e.g.
# debian:trixie-slim@sha256:..., with that digest as a label.
ARG BASE=debian:trixie-slim
FROM ${BASE}

ARG DIST=dist

LABEL org.opencontainers.image.title="Corydalis" \
      org.opencontainers.image.description="A photo library browser" \
      org.opencontainers.image.source="https://github.com/iustin/corydalis" \
      org.opencontainers.image.licenses="AGPL-3.0-or-later"

# The external tools: ImageMagick for the previews (with libheif's
# HEVC decoder for HEIC pictures), exiftool for the metadata, and
# ffmpeg for the movie frames; tini to reap their orphaned children;
# tzdata, which the TZ variable needs to set the time zone (the base
# image has it today, but nothing promises that); and the libraries
# the binaries link to (GMP, zlib).
# The base image's own packages are upgraded too, so that each build
# (e.g. the weekly rebuilds) has all of Debian's security updates; and
# apt-get update fails if an index (e.g. the security one) can't be
# downloaded, instead of building from the others. Only errors are
# shown: apt-get's -qq doesn't silence dpkg's progress (one line per
# package and step), on standard output, so that is dropped; errors go
# to standard error.
RUN apt-get update -qq --error-on=any \
 && DEBIAN_FRONTEND=noninteractive apt-get upgrade -qq -y > /dev/null \
 && DEBIAN_FRONTEND=noninteractive apt-get install -qq -y --no-install-recommends \
      imagemagick \
      libheif-plugin-libde265 \
      libimage-exiftool-perl \
      ffmpeg \
      libgmp10 \
      zlib1g \
      tini \
      tzdata \
      > /dev/null \
 && rm -rf /var/lib/apt/lists/*

# The default user; Podman's --userns=keep-id or Docker's --user map
# or replace it.
RUN groupadd --system --gid 10001 corydalis \
 && useradd --system --uid 10001 --gid 10001 --no-create-home \
      --home-dir /srv/corydalis corydalis

# With explicit modes, whatever those of the copied files (which depend
# on the builder's umask, and which artifacts downloaded in CI lose).
# COPY --chmod also applies the mode to the directories it creates, so
# the policy's directory is created first.
COPY --chmod=0755 ${DIST}/corydalis ${DIST}/db-util /usr/local/bin/
# Outside config/, so that mounting the config/ volume doesn't hide it.
RUN mkdir -p /usr/share/corydalis/magick
COPY --chmod=0644 config/magick/policy.xml /usr/share/corydalis/magick/policy.xml

# A UTF-8 locale (built into Debian's glibc): the binaries take the
# encoding of file names and of their output from it, and with the
# default C locale, non-ASCII names (e.g. Zürich) would be garbled.
ENV LANG=C.UTF-8

# The settings, the session key and the database are found relative to
# the working directory (config/ and db/), as in a plain installation.
WORKDIR /srv/corydalis
RUN mkdir -m 0700 config db cache \
 && chown corydalis:corydalis config db cache

USER corydalis
VOLUME ["/srv/corydalis/config", "/srv/corydalis/db", "/srv/corydalis/cache"]
EXPOSE 3000

ENTRYPOINT ["/usr/bin/tini", "--", "corydalis"]
CMD ["config/settings.yml", "+RTS", "-I63", "-RTS"]
