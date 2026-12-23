#
# libfloat - the float helpers and the float-aware formatted I/O
#
# A float is a four-byte long in the format libc/float.s defines.
# pass0 rewrites its operators to the helpers here; c0, c1 and peep
# see only ordinary long calls.
#
# The formatted I/O is the same _doprnt and _doscan as libc's, built
# here as well so that a program that says "-lfloat" gets these copies
# before the driver reaches libc.a.  The difference is _fnum and _atof:
# libc's are stubs that print '?' and store nothing; these are real.
# A program that does not name -lfloat keeps the smaller ones.
#
# float.s lives with libc because it is the representation's own
# history.  Building it here rather than copying it keeps one source.
#
# The .s files here are sources, so CRUFTASM is deliberately absent.
include ../../GNUmakefile.inc

.SUFFIXES:

SRCS = fwrap.s
CSRCS = fcmp.c fnum.c atof.c vprintf.c

# The core, and the formatted I/O the library overrides.  Their
# sources stay in libc and libu; these rules only choose the object
# names, which are what ar packs.
ARCHIVE = libfloat.a
BUILD = z80
OBJS = $(addprefix $(BUILD)/, fcmp.o fnum.o atof.o vprintf.o fwrap.o \
	printf.o fprintf.o sprintf.o scanf.o fscanf.o sscanf.o \
	doprnt.o doscan.o float.o)

all: $(BUILD)/$(ARCHIVE)

$(BUILD)/%.o: %.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../$<

$(BUILD)/%.o: %.s
	@mkdir -p $(BUILD)
	$(AS) $< -o $@

$(BUILD)/printf.o: ../libu/printf.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libu/printf.c

$(BUILD)/fprintf.o: ../libu/fprintf.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libu/fprintf.c

$(BUILD)/scanf.o: ../libu/scanf.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libu/scanf.c

$(BUILD)/fscanf.o: ../libu/fscanf.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libu/fscanf.c

$(BUILD)/sprintf.o: ../libc/sprintf.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libc/sprintf.c

$(BUILD)/sscanf.o: ../libc/sscanf.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libc/sscanf.c

$(BUILD)/doprnt.o: ../libc/doprnt.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libc/doprnt.c

$(BUILD)/doscan.o: ../libc/doscan.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -O -I../../include -c ../../libc/doscan.c

$(BUILD)/float.o: ../libc/float.s
	@mkdir -p $(BUILD)
	$(AS) $< -o $@

$(BUILD)/$(ARCHIVE): $(OBJS)
	rm -f $@
	$(LIB) -cr $@ $(OBJS)

target-install: all
	@mkdir -p $(MXDIR)/lib $(CPMDIR)/lib $(HOSTDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE) $(MXDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE) $(CPMDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE) $(HOSTDIR)/lib
install: target-install

clean:
	rm -rf $(BUILD)
	rm -f $(CRUFT) $(CRUFTASMGEN)

clobber: clean
	rm -f $(ARCHIVE) $(CRUFTLOG)
	rm -rf $(CRUFTDIRS)

.PHONY: all install target-install clean clobber
