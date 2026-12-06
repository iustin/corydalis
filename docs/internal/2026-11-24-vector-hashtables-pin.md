# Pinning a fixed vector-hashtables

Date: 2026-11-24. Status: accepted, in [PR
#95](https://github.com/iustin/corydalis/pull/95); to be dropped once a
fixed release is in the Stackage LTS. Written on 2026-11-28, from the
pull request and the investigation notes.
Extended on 2026-12-03 with [the vector-hashtables release and a fixed
symbolize](#the-vector-hashtables-release-and-a-fixed-symbolize-2026-12-03),
in [PR #152](https://github.com/iustin/corydalis/pull/152), which
replaces the git pin of vector-hashtables.

## Context

Names in the exif data (cameras, lenses, places...) are interned with
`symbolize`: equal texts give the same symbol, compared by pointer.
`symbolize` keeps a global table of the live symbols in a
`vector-hashtables` hash table, and removes a symbol from it, with
`alter`, in the symbol's finalizer.

A test ("Pics, build file from inode") started failing now and then
(roughly once in a dozen full test runs, as observed while working on
it), after a major collection was forced at the end of each scan (see
[The memory and cost of a rescan](2026-11-24-rescan-memory.md)): two
equal names compared as different.

The cause is in vector-hashtables 0.1.2.1. When `alter` (or `alterM`)
deletes a key, it assumes the entry is the head of its bucket's chain.
When it isn't, every entry in front of it in the chain is unlinked:
still in the table, but not found by `lookup`. So:

1. symbol X is interned, then symbol Y, whose hash lands in the same
   bucket (Y is now the head);
2. X dies, and its finalizer deletes it through `alter`, unlinking Y,
   which is alive;
3. interning Y's text again misses the table, creates a new symbol, and
   it compares unequal to Y.

It is flaky because `symbolize` seeds its hash key randomly per process
(which texts share a bucket changes each run), and depends on when
finalizers run; the forced collection made them run in the middle of
tests. It doesn't depend on the runtime (threaded at `-N1`, `-N4`,
non-threaded: similar rates). A long-running server is exposed too:
equal names can stop comparing equal.

Upstream: reported as
[vector-hashtables#43](https://github.com/klapaucius/vector-hashtables/issues/43),
with draft fixes in #44 and #46; nothing released.

## Decision

`stack.yaml` pins vector-hashtables as a `git:` extra-dep: 0.1.2.1 plus
the fix of upstream PR #46, as commit 84a8879 on a fork
(iustin/vector-hashtables), with the tag `corydalis-pin-alter-fix` so
that the commit stays reachable. The changelog and the todo list say so,
and that builds without Stack need the fix too.

The forced collection at the end of a scan was held back until the pin
was in, then added as its own change (PR #98).

## Alternatives

**Waiting for an upstream release.** Rejected: the bug can hit
production, and blocked the forced collection.

**Pinning the upstream pull request's commit directly.** Rejected: a
pull request's commits can disappear when it is rebased or closed; the
tagged fork keeps it.

**Leaving out the forced collection.** That only makes the bug rarer,
not absent, as finalizers run anyway.

## Measurements

From the reproduction programs (local tools, not in the repository;
lts-24.68, GHC 9.10.3, symbolize 1.0.3.1):

- a deterministic test of vector-hashtables alone (insert two keys of
  one bucket with `alter`, delete the first, look up the second) fails
  on 0.1.2.1 for 15 of the key pairs in 1 to 2,000, and passes with the
  fix;
- an end-to-end test (intern a text, force a major collection, intern it
  again and compare) failed in 5 to 9 of 20 runs on 0.1.2.1, and in 0 of
  20 runs at `-N1` and 0 of 20 at `-N4` with the fix.

## Consequences

- Builds depend on the fork being available.
- Drop the pin, and its notes in the changelog and the todo list, once a
  fixed vector-hashtables is in the Stackage LTS used by the project.

## The vector-hashtables release and a fixed symbolize (2026-12-03)

In [PR #152](https://github.com/iustin/corydalis/pull/152).

### Context

vector-hashtables 0.1.2.2 was released on Hackage on 2026-11-28, with
the fix for #43; it isn't in the Stackage LTS yet.

Then the CI test of `CameraInfo`'s default name ("has the camera info
default", which compares it to `"unknown"` interned again) failed twice
in a day, on two unrelated pull requests, with the vector-hashtables
fix in place: the two symbols printed the same and compared unequal.

This was a second bug, in `symbolize` 1.0.3.1 itself. It updates its
global table inside `withMVar`, which runs the update with asynchronous
exceptions unmasked. A thread killed while it interns a name leaves
the hash table half updated. The worst case is a kill during a resize:
vector-hashtables bumps the entry count, then allocates the larger
arrays; killed in between, the count stays one past the capacity. The
table then never resizes again, and every new entry is written past
the end of its arrays: other heap objects are overwritten, bucket
chains point outside the arrays, and lookups miss live symbols (a new,
unequal symbol is created) or the program crashes.

Scanning threads intern names all the time, and are killed: a new scan
cancels the running one (`launchScanFileSystem`), and
`mapConcurrently` cancels the other scans of a scan when one fails.
The tests do this often (e.g. starting 20 scans at once), and so does
the Rescan button in production. `"unknown"` showed it because it is
one of the few names that stay alive for a whole test run and are
compared with a fresh intern.

Upstream (Qqwy/haskell-symbolize) had no report or fix for this, and
no commits since March 2025.

### Decision

- vector-hashtables is now the 0.1.2.2 release, a plain Hackage
  extra-dep; the fork and its git pin are no longer used.
- symbolize is pinned as a `git:` extra-dep: 1.0.3.1 plus a fix that
  makes every access to the table use `withMVarMasked`, as commit
  bf4b418 on a fork (iustin/haskell-symbolize), with the tag
  `corydalis-pin-mask-fix` so that the commit stays reachable. The
  table code never blocks, so it can't be interrupted while masked,
  and a killed thread still stops right after its update.
- A test in `TypesSpec` interns names in threads killed at varying
  moments while the table grows (the names stay alive), and checks
  that every name, and names interned before, intern to the same
  symbols again. Each thread signals when it has interned its first
  names, so every kill lands while it interns; the delays only vary
  where.

### Alternatives

**Waiting for an upstream release.** Rejected, as for vector-hashtables:
the bug can hit production, and upstream is quiet.

**Vendoring a patched symbolize in the repository** (a local package).
Rejected: over a thousand lines of someone else's code in the
repository, for a five-line change; the fork keeps it small and easy to
drop.

**Not killing scanning threads** (stopping scans cooperatively).
Rejected: any thread that interns can be killed (timeouts, cancelled
requests), so the table itself has to be safe.

### Measurements

lts-24.68, GHC 9.10.3, vector-hashtables 0.1.2.2, on a 4-core cloud
machine:

- a vector-hashtables test locked as symbolize does (`withMVar` around
  `alter`), with the worker killed at random moments, finds the entry
  count past the capacity within a few rounds;
- a symbolize program whose worker interns new names (kept alive) and
  is killed at varying moments crashed in 9 of 10 runs (the tenth hung)
  with stock 1.0.3.1, and printed OK in 10 of 10 with the fix (about 9 s
  each); an earlier version of it had no failures in 3 runs on stock
  1.0.3.1 when the worker wasn't killed;
- the new test crashed the test program in 12 of 12 runs at `-N2` and
  `-N4` with stock 1.0.3.1 (fewer at `-N1`), and passed 14 of 14 at
  `-N1`, `-N2` and `-N4` with the fix, taking about 1.5 s on its own;
- a random sequence of `alter`, delete and lookup on 0.1.2.2, checked
  against `Data.Map`, passes: the #43 fix holds.

### Consequences

- Builds depend on the symbolize fork being available, as they did on
  the vector-hashtables one.
- The fix still has to be offered upstream; drop the symbolize pin,
  and its notes in the changelog and the todo list, once a fixed
  release is in the Stackage LTS. Drop the vector-hashtables extra-dep
  once the LTS has 0.1.2.2 (done on 2026-12-07, with lts-24.70).
- A regression of this kind shows up as the test program crashing,
  not as a failing test with a name.
