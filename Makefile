# Makefile for oniwaban-gt.
#
# Package-specific settings only; every shared rule lives in
# Makefile.common, which is an identical copy across the dmg packages
# (see ../sync-makefile-common.sh).  Run `make help' for the targets.

PACKAGE = oniwaban-gt

EL_FILES = oniwaban-gt.el

# `package-lint' is the lint tool itself.  earwig is not in a package
# archive, so it is not here: it is cloned at a pinned commit, below.
DEPS = package-lint

TEST_DIR = test

INFO_SRC = readme.org

# earwig, the package oniwaban-gt is built on, at a pinned commit, so a
# run never picks up a different earwig by accident.  To test against
# another checkout, say so explicitly: make test EARWIG_DIR=/path/to/earwig
EARWIG_URL ?= https://github.com/thndrbrrr/earwig.git
EARWIG_REV ?= ecfb12505ec72ffb8e45d25390092c0988c3e583
EARWIG_DIR ?= .deps/earwig

EXTRA_LOAD_PATH = -L $(EARWIG_DIR)

HELP_EXTRA = "  make earwig         clone earwig at EARWIG_REV into $(EARWIG_DIR)"

include Makefile.common

.PHONY: earwig
earwig: $(EARWIG_DIR)/earwig.el
	@echo "earwig: $(EARWIG_DIR) at $$(git -C $(EARWIG_DIR) rev-parse --short HEAD 2>/dev/null || echo 'not a git checkout')"

$(EARWIG_DIR)/earwig.el:
	git clone --quiet $(EARWIG_URL) $(EARWIG_DIR)
	git -C $(EARWIG_DIR) checkout --quiet $(EARWIG_REV)

# Every target that loads oniwaban-gt needs earwig first.  A stale
# oniwaban-gt.elc is loaded in preference to newer source, so the tests
# also compile first.
compile lint checkdoc check-declare: earwig
test: earwig compile
