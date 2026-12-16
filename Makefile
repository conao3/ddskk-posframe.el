## Makefile

# Copyright (C) 2019  Naoya Yamashita

# This program is free software; you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.

# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.

# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.

all:

REPO_USER    := conao3
PACKAGE_NAME := ddskk-posframe
REPO_NAME    := ddskk-posframe.el

EMACS        ?= emacs
EMACS_FLAGS  ?=
LINT_FLAGS   ?=
OFFLINE      ?= 0

ifeq ($(OFFLINE),1)
BUILD_DEPS   :=
EMACS_BATCH  = $(EMACS) -Q --batch
LINT_BATCH   = $(EMACS_BATCH)
else
BUILD_DEPS   := deps
EMACS_BATCH  = cask exec $(EMACS) -Q --batch
LINT_BATCH   = cask $(EMACS) --batch
endif
ELC          := $(PACKAGE_NAME).elc

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help deps build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Byte-compile $(PACKAGE_NAME))
	$(info   - make lint     # Run package-lint and checkdoc)
	$(info   - make test     # Test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files and dependencies)
	$(info )
	$(info Use OFFLINE=1 and EMACS_FLAGS for cached dependencies; otherwise Cask is required.)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

deps:
	cask install

build: $(BUILD_DEPS)
	$(EMACS_BATCH) $(EMACS_FLAGS) --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile $(PACKAGE_NAME).el

lint: build
	$(LINT_BATCH) $(EMACS_FLAGS) $(LINT_FLAGS) -l package-lint -f package-lint-batch-and-exit $(PACKAGE_NAME).el
	$(EMACS_BATCH) $(EMACS_FLAGS) -l checkdoc $(PACKAGE_NAME).el \
		--eval '(let ((checkdoc-create-error-function (lambda (text start &rest _) (error "%s:%d: %s" (buffer-name) (line-number-at-pos start) text)))) (checkdoc-current-buffer t))'

test: build
	$(EMACS_BATCH) $(EMACS_FLAGS) -L . -l tests/ddskk-posframe-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -rf $(ELC) .cask
