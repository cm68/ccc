# Host tools.
#
# The Whitesmith's object toolchain:
#   asz    - Z80 assembler
#   ld   - linker
#   nm   - object/archive dump
#   wslib  - archive librarian
#   size - display object sizes
#
# plus the two that belong to the compiler:
#   ccc    - the driver: runs cpp, c0, c1, peep, asz and ld
#   astpp  - AST pretty-printer, for reading what pass1 emitted
#
# All of them run on the build host and install into desthost/bin.

OUTDIR = stage1

include ../../GNUmakefile.inc

CC = gcc

# The compile itself is the default rule in GNUmakefile.inc.  There
# was a .c.o here as well, and a second one under ifeq($(CC),zxc) for
# the Hi-Tech bootstrap: both were dead, because GNU make prefers a
# pattern rule to a suffix rule and the one in the include always won.
# The bootstrap is over and zxc is gone from the tree; only the flags
# are left, and they are still guarded because "make stage1" runs this
# directory with CC=ccc.
ifeq ($(CC),gcc)
WARNS = -Wall -Werror -pedantic \
-Wdeclaration-after-statement -Werror=declaration-after-statement \
-Werror=implicit-function-declaration
CFLAGS = -m32 -std=c99 -g -O0 $(WARNS) -Dlinux -idirafter ../include
endif

#
# HOST binaries.  ar, ld, nm and size are the system's own names on
# this machine, and these are not those programs - they read micronix
# objects - so the host build wears the mx prefix and the micronix
# build below does not.  MXBINTOOLS is what goes into /bin over there
# and is named plainly.
#
ALL = asz mxld mxnm mxar mxsize ccc astpp

all: $(ALL)

# Header dependencies
asz.o: asm.h
asm.o: asm.h wsobj.h
asmz80.o: asm.h
wsobj.o: wsobj.h
ld.o: wsobj.h
nm.o: wsobj.h
wslib.o: wsobj.h
size.o: wsobj.h

# Link targets
asz: asz.o asm.o asmz80.o wsobj.o
	$(CC) $(CFLAGS) -o $@ asz.o asm.o asmz80.o wsobj.o

#
# The HOST linker is mxld: "ld" on this machine is the host's own and
# this is not it.  The micronix-hosted build below stays ld, because
# there it IS the system's linker - see MXLIBTOOLS.
#
mxld: ld.o wsobj.o
	$(CC) $(CFLAGS) -o $@ ld.o wsobj.o

mxnm: nm.o wsobj.o
	$(CC) $(CFLAGS) -o $@ nm.o wsobj.o

#
# The HOST librarian is mxar: "ar" on this machine is the host's own
# and this is not it, the same reason mxld and mxnm are spelled that
# way.  Same source as micronix's cmd/ar - the tree there symlinks to
# this file, as it does for ld, nm and size.
#
# It replaces wslib, which wrote the whitesmiths archive format: a
# 14-byte name and a 2-byte length ended by a null name.  ar writes
# the v7 header, with the date, uid, gid and mode as well, and ld
# reads both.
#
# ar.c is K&R - it is a micronix command first and a host program
# second - so it gets gnu89 and no warnings rather than the c99 and
# -Werror the rest of this directory builds with.  The micronix tree
# compiles the same file the same way.
ARCFLAGS = -m32 -w -std=gnu89 -Dlinux

mxar: ar.c ar.h
	$(CC) $(ARCFLAGS) -o $@ ar.c

wslib: wslib.o
	$(CC) $(CFLAGS) -o $@ wslib.o

mxsize: size.o
	$(CC) $(CFLAGS) -o $@ size.o

# The driver finds the passes and the runtime from argv[0] - see the
# comment on libdir in ccc.c - so nothing about where the tree lives
# is compiled in.  DEFTARGET names the system this driver produces
# binaries for when -m does not say; a driver built to run ON Micronix
# would set it to micronix, one built for CP/M to cpm.
# DEFLIB is only reached when argv[0] has no slash - a bare "ccc"
# typed at a shell, which is what a real installation gets.  A driver
# for Micronix wants /lib; a host install wants the prefix it was
# installed under.
#
# So it is built for PREFIX, not for the build tree, and there is only
# one of it.  That is what lets "make sysinstall" be a plain recursive
# copy with nothing to rebuild: the driver sitting in desthost/bin is
# already the driver that belongs in $(PREFIX)/bin.
#
# Nothing in the tree is worse off for it.  Every rule here runs the
# driver as $(CCC) - an absolute path - so argv[0] has a slash, libdir
# comes out of the path, and DEFLIB is never consulted in-tree.
CCCPREFIX ?= $(PREFIX)

ccc: ccc.c
	$(CC) $(CFLAGS) -DDEFTARGET='"micronix"' \
		-DDEFLIB='"$(CCCPREFIX)/lib"' -o $@ $<

# astpp walks the AST pass1 writes; format.h is the shape of it and
# lives in ccclib because pass2 reads it too.
#
# It gets its own flags.  Everything else here is held to c99 with
# declarations first, because it has to stay compilable by this
# compiler; astpp is a host-only debugging aid that never has to
# survive that, and it was written mixing declarations and code.
ASTPPFLAGS = -m32 -g -O0 -Wall -Werror

astpp: astpp.c ../ccclib/format.h
	$(CC) $(ASTPPFLAGS) -I../ccclib -I../cpp -o $@ $<

test: asz
	@sh tests/check-dollar.sh

# tests/ holds hand-written .s assembler cases, so its cleanup names
# what the check script produces rather than sweeping the suffix.
clean:
	rm -f $(CRUFT) $(CRUFTASM)
	rm -f tests/*.out tests/*.a tests/*.o tests/*.nam tests/*.lst tests/core

clobber: clean
	rm -f $(ALL) $(CRUFTLOG)
	rm -rf $(CRUFTDIRS)

# The driver is the user command; the assembler, the linker and the
# AST printer go in libexec beside the passes, not in lib.  mxar, mxnm
# and mxsize are ordinary tools a person uses on an object file and
# stay on the path - under the mx names, because on the path is
# exactly where "nm" and "size" would be the host's.
LIBTOOLS = asz mxld astpp
BINTOOLS = ccc mxar mxnm mxsize

install: all man-install
	@mkdir -p $(HOSTDIR)/bin $(HOSTLIBEXEC)
	$(INSTALL) $(BINTOOLS) $(HOSTDIR)/bin
	$(INSTALL) $(LIBTOOLS) $(HOSTLIBEXEC)

# ---- cross: the same tools, built to run on Micronix --------------
#
# THE OBJECT NAMES COLLIDE.  asz.o compiled by gcc for this machine
# and asz.o compiled by ccc for the Z80 cannot both be asz.o in this
# directory - make cannot tell them apart, and would hand whichever
# one happened to be there to whichever binary asked.  So the cross
# build gets a directory of its own and the source stays where it is.
#
# One pattern rule, one -o, and the two builds never meet.  The older
# way around this was to cd into the output directory and name the
# source one level up, because the driver had no -o for -c and wrote
# foo.o beside foo.c; it has one now, which is what lets this be an
# ordinary rule.  libsrc still does it the old way - see libc.
MXBUILD = mxccc

MXCFLAGS = -O -DCCC -i$(TOP)/src/include -I. -I../ccclib

$(MXBUILD)/%.o: %.c $(CCDEP)
	@mkdir -p $(MXBUILD)
	$(CCC) $(MXCFLAGS) -c -o $@ $<

# What a Micronix binary is linked from: crt0 in front, the runtime
# behind.  -lc comes after -lu as well because libu reaches back into
# libc and the linker takes one pass over the list.
MXLIBS = -L$(MXDIR)/lib -lccc -lc -lu -lc

#
# THE LIBRARIES ARE PREREQUISITES TOO.  These rules named the objects
# and not the archives, so a changed libc.a relinked nothing: asz went
# on being the binary linked against the libc of some earlier hour.
# That is how it kept the sbrk that never called the kernel after that
# sbrk had been deleted - the tool was simply never linked again, and
# make had no reason to think it should be.
#
# The micronix tree's GNUmakefile.inc has carried a note under this
# same heading for a while.  This tree had not had it.
#
# $^ would put the archives on the command line as well, and in the
# wrong place, so the recipe takes the objects out of it.
#
MXLIBDEPS = $(MXDIR)/lib/crt0.o $(MXDIR)/lib/libccc.a \
	    $(MXDIR)/lib/libc.a $(MXDIR)/lib/libu.a

define mxlink
$(LD) -s -o $@ -Ttext=0x100 $(MXDIR)/lib/crt0.o \
	$(filter-out $(MXLIBDEPS),$^) $(MXLIBS)
endef

$(MXBUILD)/asz:    $(addprefix $(MXBUILD)/,asz.o asm.o asmz80.o wsobj.o) $(MXLIBDEPS)
	$(mxlink)
$(MXBUILD)/ld:   $(addprefix $(MXBUILD)/,ld.o wsobj.o) $(MXLIBDEPS)
	$(mxlink)
$(MXBUILD)/nm:   $(addprefix $(MXBUILD)/,nm.o wsobj.o) $(MXLIBDEPS)
	$(mxlink)
$(MXBUILD)/wslib:  $(MXBUILD)/wslib.o $(MXLIBDEPS)
	$(mxlink)
$(MXBUILD)/size: $(MXBUILD)/size.o $(MXLIBDEPS)
	$(mxlink)
$(MXBUILD)/ccc:    $(MXBUILD)/ccc.o $(MXLIBDEPS)
	$(mxlink)

# The driver needs no -D of its own.  DEFTARGET and DEFLIB already
# default to "micronix" and "/lib" in ccc.c, which is exactly what a
# driver living at /bin/ccc on Micronix wants - and it is the case
# that cannot be worked out from argv[0], because a bare "ccc" typed
# at a shell says nothing about where it was found.
#
# astpp is deliberately not here.  It is a host-only debugging aid -
# it needs cpp's lexeme.h and was written mixing declarations and
# code - and nothing on the target runs it.
MXBINTOOLS = ccc wslib nm size
MXLIBTOOLS = asz ld

MXALL = $(addprefix $(MXBUILD)/,$(MXBINTOOLS) $(MXLIBTOOLS))

mx-ccc: $(MXALL)
	@$(SIZE) $(MXALL)

# Into destmicronix as a system root: the user commands in bin, the
# things the driver runs in the libexec beside them - the same split
# the host install makes, because it is the same driver making it.
#
# MXLIBEXEC in the mkdir as well as bin and lib.  It was not there, so
# this worked only while the directory happened to survive from an
# older build and stopped the moment anything cleaned - "cp: target
# destmicronix/libexec: No such file or directory" out of a tree that
# had just built everything.  The passes went into $(MXDIR)/lib then
# and so never noticed; they install under $(MXLIBEXEC) with these
# tools now, which is where the driver looks for them.
#
mx-install: mx-ccc
	@mkdir -p $(MXDIR)/bin $(MXDIR)/lib $(MXLIBEXEC)
	$(INSTALL) $(addprefix $(MXBUILD)/,$(MXBINTOOLS)) $(MXDIR)/bin
	$(INSTALL) $(addprefix $(MXBUILD)/,$(MXLIBTOOLS)) $(MXLIBEXEC)

CCCFLAGS = -DCCC -i../include

SRCS = asm.c asmz80.c asz.c ld.c wslib.c nm.c wsobj.c size.c

stage1: 
	mkdir -p stage1
	@for f in $(SRCS); do \
		b=$${f%.c}; \
		printf "%-20s" "$$f: "; \
		$(CCC) -O -DCCC -k -c $$f 2> stage1/$$b.err 1>&2 && { echo "ok"; rm -f stage1/$$b.err; } || echo "FAIL"; \
        mv $$b.tok $$b.x $$b.ast $$b.dat $$b.pp $$b.s $$b.o $(OUTDIR) 2>/dev/null ; true ;\
	done
	@echo "Stage1 complete"

sizecheck: stage1
	@echo "=== tools stage1 sizes ==="
	@./size $(STAGE1_OBJS) | \
	awk '($$1 != "text") {printf "%-12s %5d %5d %5d = %5d\n", substr($$6, 8), $$1, $$2, $$3, $$1+$$2+$$3}'

# Link stage1 tools with libccc.a
WSLD = ./ld
LIBCCC = ../ccclib/libccc.a

stage1/asz: stage1/asz.o stage1/asm.o stage1/asmz80.o stage1/wsobj.o $(LIBCCC)
	$(WSLD) -r -o $@ stage1/asz.o stage1/asm.o stage1/asmz80.o stage1/wsobj.o $(LIBCCC)

stage1/ld: stage1/ld.o stage1/wsobj.o $(LIBCCC)
	$(WSLD) -r -o $@ stage1/ld.o stage1/wsobj.o $(LIBCCC)

stage1/nm: stage1/nm.o stage1/wsobj.o $(LIBCCC)
	$(WSLD) -r -o $@ stage1/nm.o stage1/wsobj.o $(LIBCCC)

stage1/wslib: stage1/wslib.o $(LIBCCC)
	$(WSLD) -r -o $@ stage1/wslib.o $(LIBCCC)

stage1/size: stage1/size.o $(LIBCCC)
	$(WSLD) -r -o $@ stage1/size.o $(LIBCCC)

link: stage1/asz stage1/ld stage1/nm stage1/wslib stage1/size
	@echo "=== Linked stage1 tools ==="
	@ls -la stage1/asz stage1/ld stage1/nm stage1/wslib stage1/size


# CP/M tools.  Same sources, -m cpm: asz and ld use the FILE layer, so
# they link the full libcpm and take the CP/M stdio layout from
# CPMDIR/include.  wsobj.o is shared between them.
COMDIR = comccc
COMSRCS = asm.c asmz80.c asz.c ld.c wsobj.c
com-ccc:
	@mkdir -p $(COMDIR)
	@set -e; cd $(COMDIR); \
	for f in $(COMSRCS); do \
		b=$${f%.c}; \
		printf "%-12s" "$$b: " ; \
		if $(CCC) -m cpm -O -c -DCCC -DCPM -i$(CPMDIR)/include \
			-I.. -I../../include ../$$f > $$b.log 2>&1 \
			&& [ -f $$b.o ]; then \
			echo ok; \
		else echo FAIL; cat $$b.log; exit 1; fi; \
	done
	cd $(COMDIR) && $(CCC) -m cpm -S -o asz.com asm.o asmz80.o asz.o wsobj.o \
		-L$(CPMDIR)/lib -lccc > /dev/null
	cd $(COMDIR) && $(CCC) -m cpm -S -o ld.com ld.o wsobj.o \
		-L$(CPMDIR)/lib -lccc > /dev/null
	cd $(COMDIR) && $(CCC) -m cpm -O -c -DCCC -DCPM -i$(CPMDIR)/include \
		-I.. -I../../include ../ccc_cpm.c -o ccc.o
	cd $(COMDIR) && $(CCC) -m cpm -S -o ccc.com ccc.o \
		-L$(CPMDIR)/lib -lccc > /dev/null
	@echo "asz.com: `wc -c < $(COMDIR)/asz.com` bytes"
	@echo "ld.com: `wc -c < $(COMDIR)/ld.com` bytes"
	@echo "ccc.com: `wc -c < $(COMDIR)/ccc.com` bytes"

com-install: com-ccc
	@mkdir -p $(CPMDIR)/bin
	$(INSTALL) $(COMDIR)/asz.com $(COMDIR)/ld.com $(COMDIR)/ccc.com $(CPMDIR)/bin

regression:
	../../tests/regress.sh --filter src/tools/ $(REGRESS_FLAGS)

# The manual goes with what it documents.  man(1) on the target looks
# in /usr/man/man<n> - the path is in the binary - so the staged tree
# carries the pages under usr, the same as the headers.
#
# They live in man1/ rather than here, and have to: ".1" is pass1's
# AST suffix and is swept by CRUFT, so a page beside the source would
# be removed by the next "make clean".
MANPAGES = man1/ccc.1 man1/ld.1 man1/wslib.1 man1/nm.1 man1/size.1

man-install:
	@mkdir -p $(MXDIR)/usr/man/man1
	$(INSTALL) $(MANPAGES) $(MXDIR)/usr/man/man1

.PHONY: all clean clobber test install stage1 sizecheck link regression man-install com-ccc com-install

#
# vim: tabstop=4 shiftwidth=4 noexpandtab:
#
