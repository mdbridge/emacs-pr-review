EMACS_COMPILER ?= emacs


##
## Compiling to byte code:
##

# -L . lets the files find each other; package-initialize lets them find
# the packages we depend on (e.g., magit).  We clean first because a file
# can depend on macros and structures defined in the others.
compile: clean
	${EMACS_COMPILER} -Q -batch -L . -f package-initialize -f batch-byte-compile *.el

clean::
	rm -f *.elc

.PHONY: compile clean
