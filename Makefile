## Makefile

all:

REPO_USER    := conao3
PACKAGE_NAME := pile
REPO_NAME    := pile.el

EMACS        ?= emacs
ELS          := $(PACKAGE_NAME).el

export EMACS

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Check package metadata and documentation)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info This Makefile required `cask`)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

%.elc: %.el .cask
	cask exec $(EMACS) -Q --batch --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

.cask: Cask
	cask install
	touch $@

##############################

build: $(ELS:%.el=%.elc)
lint: .cask
	cask exec $(EMACS) -Q --batch -l package-lint \
		--eval '(setq package-user-dir (expand-file-name (format ".cask/%d.%d/elpa" emacs-major-version emacs-minor-version)) package-lint-batch-fail-on-warnings t)' \
		-f package-lint-batch-and-exit $(ELS)
	cask exec $(EMACS) -Q --batch -l checkdoc \
		--eval '(cl-letf (((symbol-function (quote checkdoc-show-diagnostics)) (function ignore))) (checkdoc-file "$(ELS)") (when checkdoc-pending-errors (kill-emacs 1)))'

test: build
	cask exec $(EMACS) -Q --batch -L . -l $(PACKAGE_NAME)-tests.el -f cort-test-run

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
