#!/bin/bash
#
# Copyright (C) 2013 Iustin Pop
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU Affero General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU Affero General Public License for more details.
#
# You should have received a copy of the GNU Affero General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

# Runs all the e2e checks (see README.md) from scratch: builds the
# binaries (normal and public site, unoptimised, in their own stack work
# directories), makes the two sample libraries, checks that each binary
# refuses to start with the other build's site setting, starts a server
# for each (checking that a second one on the same cache refuses to
# start, as does renaming the cache files), runs the tests (Playwright
# Test, see playwright.config.ts) and the recording scripts against
# them, and stops the servers. Exits with an error if any of them
# failed. Run from the root of the repository, after the frontend
# bundles were built (npm run build).
#
# Usage: e2e/run.sh [WORKDIR]   (default: _run/e2e, recreated)
#
# Environment: STACK (default: stack) and STACK_ARGS, e.g.
# STACK_ARGS="--ghc-build tinfo6" for older stack versions.

set -euo pipefail

if [ ! -f config/settings.yml.sample ]; then
  echo "Run this from the root of the repository" >&2
  exit 1
fi
WORK=$(realpath -m "${1:-_run/e2e}")
STACK=${STACK:-stack}
read -r -a STACK_ARGS <<<"${STACK_ARGS:-}"
export LANG=C.UTF-8 LC_ALL=C.UTF-8

rm -rf "$WORK"
mkdir -p "$WORK"

build() {
  local workdir=$1 bin=$2; shift 2
  # -O0 overrides the -O2 of non-dev builds: much faster to compile,
  # and the behaviour checked here doesn't depend on optimisation.
  "$STACK" "${STACK_ARGS[@]}" --work-dir "$workdir" build \
    --pedantic --flag corydalis:-dev "$@" --ghc-options=-O0 \
    --copy-bins --local-bin-path "$bin"
}
echo "== Building the binaries"
echo "  - flavour private"
build .stack-e2e "$WORK/bin"
echo "  - flavour public"
build .stack-e2e-public "$WORK/public-bin" --flag corydalis:public-site

echo "== Making the libraries"
# Both at once, as they take a while (one exiftool run per image).
(e2e/setup.sh "$WORK/normal" "$WORK/bin" &&
   e2e/add-movie.sh --paired "$WORK/normal") &
normal_setup=$!
e2e/setup.sh "$WORK/public" "$WORK/public-bin"
# The sample settings are for a private site.
sed -i 's/^site:.*/site: public/' "$WORK/public/settings.yml"
e2e/add-problem.sh "$WORK/public"
e2e/add-movie.sh "$WORK/public"
wait "$normal_setup"

FAILED=()
# Runs one step, recording (but not stopping on) its failure.
check() {
  local name=$1; shift
  echo "== $name"
  local start=$SECONDS
  if "$@"; then
    echo "-- $name: passed in $((SECONDS - start))s"
  else
    echo "-- $name: FAILED in $((SECONDS - start))s"
    FAILED+=("$name")
  fi
}

# Checks that a binary refuses to start with the other build's site
# setting, before doing anything else (the settings are otherwise
# those of a library, whose server isn't started yet).
refuses() {
  local name=$1 bin=$2 site=$3
  local settings=$WORK/$name/wrong-site.yml out status=0
  sed "s/^site:.*/site: $site/" "$WORK/$name/settings.yml" > "$settings"
  out=$(PORT=3009 timeout 60 "$bin/corydalis" "$settings" 2>&1) || status=$?
  if [ "$status" -ne 1 ] || [[ "$out" != *"; not starting"* ]]; then
    echo "Expected exit status 1 and a refusal, got $status; output:"
    echo "$out"
    return 1
  fi
}
check "private build refuses site: public" refuses normal "$WORK/bin" public
check "public build refuses site: private" refuses public "$WORK/public-bin" private

PIDS=()
cleanup() {
  for p in "${PIDS[@]}"; do kill "$p" 2>/dev/null || true; done
}
trap cleanup EXIT

# Starts a server for the given library on the given port, and waits
# until it answers.
start() {
  local name=$1 bin=$2 port=$3
  PORT=$port APPROOT=http://localhost:$port \
    "$bin/corydalis" "$WORK/$name/settings.yml" > "$WORK/$name/server.log" 2>&1 &
  local pid=$!
  PIDS+=("$pid")
  for _ in $(seq 1 60); do
    # Checked first, so that another server already on the port (whose
    # answers the curl would get) is reported, not used.
    if ! kill -0 "$pid" 2>/dev/null; then break; fi
    if curl -sf -o /dev/null "http://localhost:$port/auth/login"; then return; fi
    sleep 1
  done
  echo "The $name server didn't start; its log:" >&2
  cat "$WORK/$name/server.log" >&2
  exit 1
}
# Not 3000, so as not to conflict with a development server.
start normal "$WORK/bin" 3001
start public "$WORK/public-bin" 3002

# Checks that a command refuses to run on a library's cache directory
# while its server runs, naming the lock file as in use (the lock is
# taken by another process here, unlike in the unit tests).
refuses_locked() {
  local lock=$1 out status=0
  shift
  out=$(timeout 60 "$@" 2>&1) || status=$?
  if [ "$status" -ne 1 ] || [[ "$out" != *"$lock"* ]] || [[ "$out" != *"in use"* ]]; then
    echo "Expected exit status 1 and a refusal naming $lock as in use, got $status; output:"
    echo "$out"
    return 1
  fi
}
check "second server refuses a cache in use" refuses_locked "$WORK/normal/lib/cache/.lock" \
  env PORT=3009 "$WORK/bin/corydalis" "$WORK/normal/settings.yml"
check "cache rename refuses a cache in use" refuses_locked "$WORK/normal/lib/cache/.lock" \
  "$WORK/bin/db-util" -c "$WORK/normal/settings.yml" rename-cache

# A dry run changes nothing, so it doesn't take the lock.
rename_dry_run() {
  local out
  out=$(timeout 60 "$WORK/bin/db-util" -c "$WORK/normal/settings.yml" \
          rename-cache --dry-run 2>&1) || { echo "$out"; return 1; }
  if [[ "$out" != *"Would rename 0 cache files"* ]]; then
    echo "Unexpected output: $out"
    return 1
  fi
}
check "cache rename dry run while serving" rename_dry_run

export CORYDALIS_URL=http://localhost:3001
export CORYDALIS_PASSWORD_FILE=$WORK/normal/password
export CORYDALIS_PUBLIC_URL=http://localhost:3002
export CORYDALIS_PUBLIC_PASSWORD_FILE=$WORK/public/password
export CORYDALIS_PUBLIC_LIB=$WORK/public/lib
export E2E_OUT=$WORK/out
check tests npx playwright test -c e2e/playwright.config.ts --forbid-only

# These only record (reports and screenshots, for a person to look at);
# they fail only if they crash or miss an element.
check "pages (records only)" node e2e/pages.cjs "$WORK/out/pages"
check "plots (records only)" node e2e/plots.cjs "$WORK/out/plots"
# shots.cjs needs a library with problems, so it uses the public server.
check "shots (records only)" env CORYDALIS_URL="$CORYDALIS_PUBLIC_URL" \
  CORYDALIS_PASSWORD_FILE="$CORYDALIS_PUBLIC_PASSWORD_FILE" \
  node e2e/shots.cjs "$WORK/out/shots"

names=(normal public)
for i in "${!names[@]}"; do
  if ! kill -0 "${PIDS[$i]}" 2>/dev/null; then
    echo "The ${names[$i]} server died during the run; see $WORK/${names[$i]}/server.log"
    FAILED+=("${names[$i]} server")
  fi
done

# Server errors the browser can't see (e.g. an error image sent with a
# 200). Expected: the stale CSRF token of tests/flagging.spec.ts, and
# the public library's problem picture (add-problem.sh).
check "normal server log" e2e/check-log.sh "$WORK/normal/server.log" \
  "\\[Warn#yesod-core\\] A valid CSRF token wasn't present"
check "public server log" e2e/check-log.sh "$WORK/public/server.log" \
  '^Error for image 2024-12-01 Broken 99/IMG_BAD: convert failed \(ExitFailure 1\)'

if [ ${#FAILED[@]} -gt 0 ]; then
  echo "Failed: ${FAILED[*]} (output in $WORK/out, server logs in $WORK/*/server.log)"
  exit 1
fi
echo "All e2e checks passed (output in $WORK/out)"
