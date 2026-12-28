EMACS ?= emacs

# early-init.el and init.el are byte-compiled on purpose: loading them from
# source runs their `eval-when-compile' forms at startup, which pulls in
# package.el and use-package (~150ms).  Keep the .elc files around.
SOURCES := early-init.el init.el $(wildcard modules/*.el)

all: compile

compile: ## Byte-compile the whole configuration
	${EMACS} -Q -batch -f batch-byte-compile ${SOURCES}

clean: ## Remove build artifacts
	rm -f early-init.elc
	rm -f init.elc
	rm -f modules/*.elc
	rm -f modules/features/*.elc

install: clean ## (re)install Emacs from scratch
	rm -rf elpa
	rm -rf eln-cache
	${EMACS} -Q -batch -f batch-byte-compile ${SOURCES}

emacs: compile ## Byte-compile the configuration (default target)

# Note: the eln-cache is deliberately *not* removed here.  The configuration
# is loaded from .elc (a .eln is shadowed by a .elc), so the cache only holds
# native compiled packages - dropping it forces them to be compiled again.

report:
	${EMACS} -Q -batch --debug-init -f batch-byte-compile ${SOURCES}
	$(EMACS) -nw --debug-init -f use-package-report

.PHONY: all compile clean install emacs report
