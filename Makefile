# this is only used for custom development!
# well, except for the release target

SHELL=/bin/bash
RELEASE_FLAG=--flag corydalis:-dev

all: build

build:
	stack build

devel:
	HOST=127.0.0.1 yesod devel --host 127.0.0.1

profiling:
	stack build --profile --flag corydalis:dev

%.ps: %.hp
	hp2ps -c $<

%.pdf: %.ps
	ps2pdf $<

view: corydalis.ps
	gv -orientation seascape $<

%.html: %.md
	pandoc -s -o $@ $<

this-week:
	date +'%Y.%V'
.PHONY: this-week

git-version:
	@if test -d .git; then \
	  git describe --dirty --always > $@ ; \
	elif test ! -f $@ ; then \
	  echo "Error: cannot generate the '$@' file!"; exit 1; \
	fi
	@echo "New git version:"
	@cat $@

.PHONY: clean-git-version
clean-git-version:
	@echo "Force cleaning the git-version file..."
	@rm -f git-version

.PHONY: regen-git-version
regen-git-version: clean-git-version git-version

# Target to use after cloning from git
.PHONY: bootstrap
bootstrap:
	@echo Installing npm dependencies...
	npm ci
	@echo One-shot checking of TypeScript syntax...
	npm run type-check-oneshot
	@echo One-shot bundling the TypeScript and CSS...
	npm run build

# Checks that the files in static/ are all used
# (see "Static files" in docs/devel.md); needs a 'make bootstrap' first.
.PHONY: check-static
check-static:
	bash build/check-static

# Continuous typescript compilation
.PHONY: ts-watch
ts-watch:
	npm run type-check

# Incremental rebuild and installs binaries in dist/ with the current settings
# (vs. release which is clean build).
# The static files are embedded as they are in static/, so check them
# first (e.g. for leftover source maps of a development bundle).
dist: check-static
	@mkdir -p dist/
	stack --work-dir .stack-release install --local-bin-path dist/ $(RELEASE_FLAG)
	rm -rf dist/store-versioned

# The release builds' dependencies, the same for both variants (only
# Corydalis has the public-site flag). They are stored in the Stack
# root, so the release targets' clean builds don't rebuild them; CI
# builds them first, in a step of their own. Without terminal output
# (progress bars), and with each package's build output in its log
# file instead of the console (except for failures).
.PHONY: release-deps
release-deps:
	stack --no-terminal --no-interleaved-output --work-dir .stack-release build --only-dependencies $(RELEASE_FLAG)

# An entire clean build and install of production binaries in dist/.
release: clean lint doc regen-git-version bootstrap check-static
	rm -rf .stack-release
	stack --work-dir .stack-release build --pedantic $(RELEASE_FLAG) $(FLAGS)
	stack --work-dir .stack-release install --local-bin-path dist/ $(RELEASE_FLAG) $(FLAGS)
	rm -rf dist/store-versioned

.PHONY: demo-release
demo-release:
	$(MAKE) release FLAGS="--flag corydalis:public-site"

# A clean build of production binaries for the container images, in
# $(IMAGE_DIST). Unlike 'release', it doesn't run clean, lint, doc or
# bootstrap: lint and doc need hlint and mkdocs, and are checked by
# the release builds that a tagged commit must pass; and without
# bootstrap, both variants can be built in turn, the second rebuilding
# only Corydalis. It runs Stack without terminal output (progress
# bars), and with each package's build output in its log file instead
# of the console (except for Corydalis's warnings, and failures), as it
# is meant for CI. Run 'make bootstrap' first, then (the first step
# optional):
#   make release-deps
#   make image-release
#   make image-release IMAGE_DIST=dist-public FLAGS="--flag corydalis:public-site"
IMAGE_DIST=dist
.PHONY: image-release
image-release: regen-git-version check-static
	$(if $(strip $(IMAGE_DIST)),,$(error IMAGE_DIST must not be empty))
	rm -rf .stack-release $(IMAGE_DIST)
	stack --no-terminal --no-interleaved-output --work-dir .stack-release build --pedantic $(RELEASE_FLAG) $(FLAGS)
	stack --no-terminal --no-interleaved-output --work-dir .stack-release install --local-bin-path $(IMAGE_DIST)/ $(RELEASE_FLAG) $(FLAGS)
	rm -rf $(IMAGE_DIST)/store-versioned

doc:
	mkdocs build -s

haddock:
	cabal configure \
	  --package-db=clear \
	  --package-db=global \
	  --package-db=$$(stack path --snapshot-pkg-db) \
	  --package-db=$$(stack path --local-pkg-db)
	cabal haddock --internal --haddock-options=--ignore-all-exports

clean:
	rm -rf site/ dist/

.PHONY: really-clean
really-clean: clean
	rm -rf .stack-*

# Coverage of both codebases, as lcov reports in coverage/hs/lcov.info
# (Haskell) and coverage/ts/lcov.info (TypeScript).
coverage: coverage-hs coverage-ts

coverage-hs:
	stack --work-dir .stack-coverage test --coverage \
		--flag corydalis:dev --pedantic --keep-going
	mkdir -p coverage/hs
	hpc-codecov -b .stack-coverage -o coverage/hs/lcov.info -f lcov -x Main stack:all

coverage-ts:
	npm run coverage

# End-to-end browser checks against a real server (see e2e/README.md);
# needs Chromium for Playwright (npx playwright install chromium), and
# the frontend bundles built.
.PHONY: e2e
e2e:
	e2e/run.sh

# Fast tests with ghc options from
# https://rybczak.net/2016/03/26/how-to-reduce-compilation-times-of-haskell-projects/
test:
	stack --work-dir .stack-test test --pedantic \
		--keep-going --flag corydalis:dev \
		--ghc-options="-j +RTS -A128m -n2m -RTS"

fast-tests:
	stack --work-dir .stack-test test --pedantic --file-watch \
		--keep-going --flag corydalis:dev \
		--ghc-options="-j +RTS -A128m -n2m -RTS"

fast-build:
	stack --work-dir .stack-test build --file-watch --flag corydalis:dev

coverage-watch:
	stack --work-dir .stack-coverage test --file-watch --coverage --flag corydalis:dev

lint:
	@rm -f lint-report.html
	hlint \
	  --cross \
	  --report=lint-report.html -c \
	  --cpp-define=DEVELOPMENT=1 \
	  src/ test/

lentil:
	lentil src js css templates test

.PHONY: build devel profiling view release doc haddock clean test dist coverage coverage-hs coverage-ts
.INTERMEDIATE: %.ps
