#
# libcpm - the CP/M runtime and startup object
#
# libcpm/GNUmakefile (ccc tree)
#
# The pass runtime, not a general CP/M C library: open/create/read/
# write/seek/close, sbrk, exit and the signal/alarm stubs, plus the
# buffered stdio the tools need.  The CP/M-specific stdio.h is the one
# in cpm/include; the rest of the headers are the tree's usual set.
#
# libcpmp.a is the same file layer with the drive/user idiom compiled
# out.  c0 and c1 open only the driver's CCCn files on the current
# drive, and on a 62K TPA the few hundred bytes it costs are the
# difference between c1 building fold.c and not.  The full libcpm.a is
# for the driver, the tools and pass0, which do handle include drives.
#

ARCHIVE = libcpm.a
ARCHIVE_MIN = libcpmp.a

# The .s files here are sources, so CRUFTASM is deliberately absent.
include ../../GNUmakefile.inc

.SUFFIXES:

SRCS = p1cpm_s.s
CSRCS = p1cpm.c p1drv.c stdio.c

BUILD = z80
OBJS = $(addprefix $(BUILD)/,$(SRCS:.s=.o) $(CSRCS:.c=.o))
MINOBJS = $(BUILD)/p1cpmp.o $(BUILD)/p1cpm_s.o

all: $(BUILD)/$(ARCHIVE) $(BUILD)/crtcpm.o $(BUILD)/$(ARCHIVE_MIN)

#
# -i cpm/include first: only stdio.h lives there, and it must be the
# CP/M FILE layout.  -I ../include finds the rest of the headers.
#
$(BUILD)/%.o: %.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -m cpm -O -i../../cpm/include -I../../include -c ../$<

$(BUILD)/%.o: %.s
	@mkdir -p $(BUILD)
	$(AS) $< -o $@

$(BUILD)/$(ARCHIVE): $(OBJS)
	rm -f $@
	$(LIB) -cr $@ $(OBJS)

$(BUILD)/crtcpm.o: crtcpm.s
	@mkdir -p $(BUILD)
	$(AS) $< -o $@

$(BUILD)/p1cpmp.o: p1cpm.c $(CCDEP)
	@mkdir -p $(BUILD)
	cd $(BUILD) && $(CCC) -m cpm -O -DCPM_NOUSER \
		-i../../cpm/include -I../../include -c ../p1cpm.c -o p1cpmp.o

$(BUILD)/$(ARCHIVE_MIN): $(MINOBJS)
	rm -f $@
	$(LIB) -cr $@ $(MINOBJS)

target-install: all
	@mkdir -p $(CPMDIR)/lib $(MXDIR)/lib $(HOSTDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE) $(BUILD)/crtcpm.o $(CPMDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE) $(BUILD)/crtcpm.o $(MXDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE) $(BUILD)/crtcpm.o $(HOSTDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE_MIN) $(CPMDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE_MIN) $(MXDIR)/lib
	$(INSTALL) $(BUILD)/$(ARCHIVE_MIN) $(HOSTDIR)/lib
install: target-install

clean:
	rm -rf $(BUILD)
	rm -f $(CRUFT) $(CRUFTASMGEN)

clobber: clean
	rm -f $(ARCHIVE) $(ARCHIVE_MIN) $(CRUFTLOG)
	rm -rf $(CRUFTDIRS)

regression:
	../../tests/regress.sh --filter src/libcpm/ $(REGRESS_FLAGS)

.PHONY: all install target-install clean clobber regression

# vim: set tabstop=4 shiftwidth=4 noexpandtab:
