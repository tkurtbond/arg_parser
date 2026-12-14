# Builds and installs the library, without Alire.  gprinstall copies
# whatever lib/ holds without building it, so install builds first: a
# checkout pulled but not rebuilt would otherwise install new sources
# beside .ali files compiled from the old ones, and a program built
# against them could fail to bind ("... must be recompiled").
#
# gprinstall refuses to install a project that is already installed,
# but only after it has copied the new sources over the old ones.  So
# install first uninstalls a copy that gprinstall --list shows.  It
# does that without -f, so an installed file that was changed since it
# was installed stops the install with nothing removed: look at it,
# then run gprinstall -f --uninstall yourself if it can go.
#
#   make                                           # build
#   make install GPRINSTALL="gprinstall --prefix=DIR"
#   make install BUILD=release                     # the release profile

GPRBUILD   ?= gprbuild
GPRINSTALL ?= gprinstall
BUILD      ?= development

.PHONY: build install uninstall

build:
	$(GPRBUILD) -p -P arg_parser.gpr -XBUILD=$(BUILD)

install: build
	if $(GPRINSTALL) --list | grep -qx ' *arg_parser *'; then \
	  $(GPRINSTALL) --uninstall -P arg_parser.gpr; \
	fi
	$(GPRINSTALL) -f -p -P arg_parser.gpr -XBUILD=$(BUILD)

uninstall:
	$(GPRINSTALL) --uninstall -P arg_parser.gpr
