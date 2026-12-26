#
# Makefile for ccc peephole optimizer
#


include ../../GNUmakefile.inc

# Host-generated .s listings in this directory use the Z280 compiler.
HOSTASMFLAGS += -2

CC = gcc

ifeq ($(CC),gcc)
WARNS = -Wall -Werror -std=gnu89 -Werror=declaration-after-statement
DEBUG = -ggdb3 -O0
CFLAGS = -m32 $(DEBUG) $(WARNS) -I.
LDFLAGS = -m32 $(DEBUG)
endif

ifeq ($(CC),ccc)
CFLAGS = -I. -I../ccclib
endif

INC = -I../include -I../ccclib

OUTDIR = stage1

# Z80 compiler used by `sizecheck`.  ccc is the only one now; zc3
# was the Hi-Tech bootstrap.
ZCC = ccc
# -O, because -O is what ships.  A size report taken without the
# peephole measures a binary nobody builds, and it is the number that
# decides whether a pass fits.
ZCFLAGS = -O -DCCC $(INC)
ZCC_ASM = -s
ZCC_ASMEXT = s
SIZEDIR = sizecheck-$(ZCC)

SOURCES = peep.c regs.c rules.c pool.c value.c
OBJECTS = $(SOURCES:.c=.o)
HEADERS = peep.h

all: peep2

# The compile itself is the default rule in GNUmakefile.inc; this
# just says what every object here depends on besides its source.
$(OBJECTS): $(HEADERS)

peep2: $(OBJECTS)
ifeq ($(CC),gcc)
	$(CC) $(LDFLAGS) -o $@ $(OBJECTS)
else
	ccc -o peep2 $(OBJECTS)
endif

clean:
	rm -f $(OBJECTS) peep2 $(CRUFT) $(CRUFTASM)

clobber: clean
	rm -f ./peep2 $(CRUFTLOG)
	rm -rf $(CRUFTDIRS)

install: peep2
	@mkdir -p $(HOSTLIBEXEC)
	$(INSTALL) peep2 $(HOSTLIBEXEC)/peep2

# Stage1: build each source through the compiler being developed
stage1: peep
	mkdir -p $(OUTDIR)
	@for f in $(SOURCES); do \
		b=$${f%.c}; \
		printf "%-12s" "$$b: "; \
		if $(CCC) -O -s -DCCC $(INC) -I. $$f \
			> $(OUTDIR)/$$b.err 2>&1 && [ -f $$b.s ]; then \
			mv $$b.s $(OUTDIR)/ ; echo "ok"; \
		else echo "FAIL"; cat $(OUTDIR)/$$b.err; fi \
	done

# The peephole built by ccc itself, for the simulator - the same
# differential the other passes have.  It runs on the Z80 too, over
# the assembly c1 emits, so its own footprint is as much a part of
# self-hosting as theirs.  CCCOPT=-O by default: peep optimises its
# own build like everything else.
CCCOPT = -O
PEEPDIR = $(abspath .)
LIBDIR = $(abspath ../ccclib)
CPPSRC = $(abspath ../cpp)
LIBSRCINC = $(abspath ../include)

#
# The XXXXXX check that used to be here was dead and is now redundant.
# Dead: it ran "grep XXXXXX $b.s" while compiling with -k -c, and -k
# keeps the .s in /tmp under the compiler's pid rather than beside the
# source - so it grepped a file that was never there, grep returned
# non-zero, and the marker check silently never fired.
#
# Redundant: c1 counts its markers and fails, so a punted shape stops
# the compile and takes the FAIL branch below on its own.  Dropping -k
# with it stops this rule leaving five files per source in /tmp, which
# is what an unlucky pid collision later trips over.
#
mx-ccc:
	@mkdir -p mxccc
	@set -e; cd mxccc ; export PATH=$(HOSTDIR)/bin:$$PATH ; \
	for f in $(SOURCES); do \
		b=$${f%.c}; \
		printf "%-12s" "$$b: " ; \
		if $(CCC) -2 $(CCCOPT) -c -DCCC -i$(LIBSRCINC) \
			-I$(PEEPDIR) -I$(LIBDIR) -I$(CPPSRC) $(PEEPDIR)/$$f > $$b.log 2>&1 \
			&& [ -f $$b.o ]; then \
			echo ok; \
		else echo FAIL; cat $$b.log; exit 1; fi \
	done
	cd mxccc && $(LD) -s -o peep2.mx -Ttext=0x100 \
		$(MXDIR)/lib/crt02.o $$(ls *.o 2>/dev/null) \
		$(MXDIR)/lib/libccc2.a $(MXDIR)/lib/libc2.a \
		$(MXDIR)/lib/libu2.a $(MXDIR)/lib/libc2.a
	@$(SIZE) mxccc/peep2.mx

sizecheck:
	mkdir -p $(SIZEDIR)
	@export ROOTDIR=$(TOP) ; o="" ; for f in $(SOURCES); do \
		b=$${f%.c}; \
		o="$$o $(SIZEDIR)/$$b.o" ; \
		printf "%-12s" "$$b: " ; \
		$(ZCC) -c $(ZCFLAGS) $$f > $(SIZEDIR)/$$b.err 2>&1 \
			&& mv $$b.o $(SIZEDIR)/$$b.o \
			&& echo "ok" || echo "FAIL" ; \
	done ; \
	$(SIZE) $$o

regression:
	../../tests/regress.sh --filter ccc/peep/ $(REGRESS_FLAGS)

# The self-hosted pass, installed into destmicronix/libexec under the
# name the driver runs it by - the compiler as it runs on the machine
# it targets.  A system root, not a pile of .mx files: bin, lib and
# libexec laid out the way Micronix wants them, so the tree can be
# copied straight onto a filesystem and used.
mx-install: mx-ccc
	@mkdir -p $(MXLIBEXEC)
	$(INSTALL) mxccc/peep2.mx $(MXLIBEXEC)/peep2

# The CP/M image.  Same sources, same driver, -m cpm: the runtime
# comes out of cpm/ instead of micronix/, crtcpm starts it, libcpm
# turns the calls into BDOS calls, and the driver strips the object
# header so what is left is what CP/M loads at 0x100.
com-ccc: 
	@mkdir -p comccc
	@set -e; cd comccc ; \
	for f in $(SOURCES); do \
		b=$${f%.c}; \
		printf "%-12s" "$$b: " ; \
		if $(CCC) $(CCCOPT) -m cpm -c -DCCC -DCPM -i$(CPMDIR)/include \
			-I$(PEEPDIR) -I$(LIBDIR) -I$(CPPSRC) $(PEEPDIR)/$$f > $$b.log 2>&1 \
			&& [ -f $$b.o ]; then \
			echo ok; \
		else echo FAIL; cat $$b.log; exit 1; fi \
	done
	cd comccc && $(CCC) -m cpm -S -o peep.com $$(ls *.o 2>/dev/null) \
		-L$(CPMDIR)/lib -lccc > /dev/null
	@echo "peep.com: `wc -c < comccc/peep.com` bytes"

com-install: com-ccc
	@mkdir -p $(CPMDIR)/bin
	$(INSTALL) comccc/peep.com $(CPMDIR)/bin

# The manual goes with what it documents.  man(1) on the target looks
# in /usr/man/man<n> - the path is in the binary - so the staged tree
# carries the pages under usr, the same as the headers.
#
# They live in man1/ rather than here, and have to: ".1" is pass1's
# AST suffix and is swept by CRUFT, so a page beside the source would
# be removed by the next "make clean".
MANPAGES = man1/peep.1

man-install:
	@mkdir -p $(MXDIR)/usr/man/man1
	$(INSTALL) $(MANPAGES) $(MXDIR)/usr/man/man1

.PHONY: mx-ccc all clean clobber install stage1 sizecheck regression mx-install com-ccc com-install man-install

# vim: tabstop=4 shiftwidth=4 noexpandtab:
