# The one list of checks is CONTRIBUTING.md, section Checks; `all` runs it.
HS_FILES := $(shell find app src test -name '*.hs')
LIBRARY_MODULES := $(shell find src -name '*.hs' | sed -e 's|^src/||' -e 's|\.hs$$||' -e 's|/|.|g')
COMPARE_BRANCH ?= main
# One set of compiler flags for build and test, and build folders of their
# own for coverage and doctest: changed flags or a changed configuration
# rebuild every module. The coverage build also writes its .hie files apart,
# or weeder and stan would read them.
GHC_FLAGS := --ghc-options=-Werror
COVERAGE_BUILD := dist-coverage
COVERAGE_FLAGS := $(GHC_FLAGS) --ghc-options=-hiedir=$(COVERAGE_BUILD)/hie
DOCTEST_BUILD := dist-doctest

.PHONY: all text format-check lint build dead static test coverage diff doctest duplication audit format clean help

all: text format-check lint build dead static coverage diff doctest duplication audit  ## every check, cheap ones first

text:  ## whitespace, mail addresses, forbidden words, Markdown
	scripts/check-text $$(git ls-files)

format-check:  ## fail if a file is not formatted
	fourmolu --mode check $(HS_FILES)
	cabal-gild --mode=check dc09.cabal

lint:  ## hlint, every hint a failure
	hlint app src test

build:  ## compile every component with warnings as errors
	cabal build all $(GHC_FLAGS)

dead:  ## code nobody calls; reads the .hie files of build
	weeder --config weeder.toml --hie-directory .hie --require-hs-files

static:  ## stan observations; reads the .hie files of build
	stan --hiedir=.hie --cabal-file-path=dc09.cabal --short

test:  ## unit and integration tests
	cabal test all $(GHC_FLAGS) --test-show-details=direct

coverage:  ## tests with coverage, written to lcov.info
	cabal test all $(COVERAGE_FLAGS) --builddir=$(COVERAGE_BUILD) --enable-coverage --test-show-details=direct
	@# The counts of both test suites, for the modules of the library only.
	hpc sum --union --output=$(COVERAGE_BUILD)/all.tix $(addprefix --include=,$(LIBRARY_MODULES)) \
	    $$(find $(COVERAGE_BUILD) -path '*/tix/*' -name '*.tix')
	hpc-codecov --format=lcov --out=lcov.info \
	    --mix=$$(find $(COVERAGE_BUILD) -type d -path '*/build/extra-compilation-artifacts/hpc/vanilla/mix') \
	    $(COVERAGE_BUILD)/all.tix

diff:  ## at least 85 % of the changed lines covered
	diff-cover lcov.info --compare-branch=$(COMPARE_BRANCH) --fail-under=85

doctest:  ## examples in haddock comments
	cabal repl lib:dc09 --builddir=$(DOCTEST_BUILD) --with-compiler=$$(command -v doctest) \
	    --repl-options=-Wno-missing-export-lists

# jscpd 5 skips the files of .gitignore by itself; an empty scan is a failure.
duplication:  ## at most 3 % duplicated lines in blocks of 50 tokens
	jscpd --min-tokens 50 --threshold 3 --fail-on-empty --reporters console src app test

audit:  ## dependencies against the Haskell security advisories, but the accepted ones
	scripts/audit-test
	scripts/audit

format:  ## rewrite files in place
	fourmolu -i $(HS_FILES)
	cabal-gild dc09.cabal

clean:  ## remove build output and reports
	cabal clean
	rm -rf $(COVERAGE_BUILD) $(DOCTEST_BUILD) .hie lcov.info *.tix

help:  ## this list
	@grep -E '^[a-z-]+:.*?## .*$$' $(MAKEFILE_LIST) | awk 'BEGIN {FS = ":.*?## "}; {printf "  %-14s %s\n", $$1, $$2}'
