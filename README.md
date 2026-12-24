# ccc — a self-hosting C compiler for the Z80

ccc is a C compiler for the Z80 written in C, small enough to run on the
machines it targets. It compiles itself on Micronix and on CP/M 3, and the
compiler's own sources are the main test corpus: the same four passes, the
assembler, the linker and the driver are rebuilt by the images they produce.

The tree is spare on purpose. There is one compiler source, three ways to
build it, one runtime per target, and a small object toolchain. Everything
that is not needed for those is either documentation, a test, or in `attic/`.
The size and memory budget is measured and tracked in
[`BASELINE.md`](BASELINE.md).

## The pipeline

```
 .c ──cpp──> .x + .n ──c0──> .1 + .2 ──c1──> .s ──[peep]──> .s ──asz──> .o ──ld──> image
```

| Stage | Program | Reads | Writes |
|-------|---------|-------|--------|
| Preprocess and normalize | `cpp` (`pass0`) | `.c` | `.x` lexeme stream, `.n` name sidecar |
| Parse and analyze | `c0` (`pass1`) | `.x`, `.n` | `.1` AST, `.2` data assembly |
| Generate code | `c1` (`pass2`) | `.1`, `.2`, `.n` | `.s` |
| Peephole (with `-P`/`-O`) | `peep` | `.s` | `.s` |
| Assemble | `asz` | `.s` | `.o` |
| Link | `ld` | `.o`, `.a` | executable or `.com` |

The passes are separate programs. That is a memory decision, not a modularity
fashion: on a 62K CP/M TPA, four smaller images with one live working set at a
time go where one compiler image would not. The driver runs them in order and
owns the temporary files.

`.x` is a compact token stream. `.n` is the identifier sidecar: names travel
through `cpp` and `c0` as 2-byte ids, and `c1` turns them back into symbols.
`.2` is assembly for globals, string data and static initializers — things
`c0` can emit without seeing the whole program.

## The three forms of the compiler

The driver is one source, `src/tools/ccc.c`, built for three systems. The
compiler proper (the four passes and the tools) is built for two native
systems and for the host.

### 1. Host cross compiler — Linux

```
make               # host cross compiler + Z80 runtime
make host          # just the host compiler; the runtime is `make target`
```

`desthost` is a complete cross-toolchain that runs on the build machine:

| Path | Contents |
|------|----------|
| `desthost/bin/ccc` | the driver; compiles **for** the Z80 |
| `desthost/libexec` | `pass0`, `c0`, `c1`, `peep`, `asz`, `mxld`, `astpp` |
| `desthost/lib` | the Z80 runtime: `libc.a`, `libu.a`, `libcpm.a`, `libcpmp.a`, `libccc.a`, `libfloat.a`, `crt0.o`, `crtcpm.o` |
| `desthost/usr/include` | target headers for Micronix |
| `desthost/lib/include` | the same headers in the flat layout, plus the CP/M `stdio.h` overlay |

The host `ccc` defaults to `-mnix` (Micronix `.mx`) and takes `-cpm` for a
CP/M `.com`. `-m micronix|cpm` still exists; `-mnix`/`-cpm` are the readable
spellings. A CP/M link uses `crtcpm.o` and `libcpm.a`, and strips the 16-byte
object header from the image; a Micronix link uses `crt0.o` and `libu.a`.

The host object tools wear an `mx` prefix because their names would otherwise
collide with the host's own: `mxld`, `mxar`, `mxnm`, `mxsize`. The assembler
is `asz`; the driver invokes it by that name.

### 2. Native Micronix compiler

```
make -C src micronix
```

`destmicronix` is a Micronix system root, built by the host cross compiler:

| Path | Contents |
|------|----------|
| `destmicronix/bin` | `ccc`, `nm`, `size`, `wslib` |
| `destmicronix/libexec` | `pass0`, `c0`, `c1`, `peep`, `asz`, `ld` |
| `destmicronix/lib` | the Micronix runtime |

This is the compiler that runs on the Micronix machine. It produces `.mx`
images for itself and can cross-build a CP/M `.com` with `-cpm`; `-mnix` is
the default.

### 3. Native CP/M compiler

```
make -C src cpm
```

`destcpm` is the flat CP/M distribution: 8.3 names, no directories.

| Path | Contents |
|------|----------|
| `destcpm/bin` | `cpp.com` / `pass0.com`, `c0.com`, `c1.com`, `peep.com`, `asz.com`, `ld.com`, `ccc.com` |
| `destcpm/lib` | `libc.a`, `libcpm.a`, `libcpmp.a`, `libccc.a`, `libfloat.a`, `crtcpm.o` |
| `destcpm/include` | the CP/M headers and the generic target headers |

`ccc.com` runs in a 62K CP/M 3 TPA. It has no `fork`, so it writes the whole
pipeline to `CCC.SUB` and chains to `SUBMIT` with BDOS 47. The CCP folds the
command line to upper case, so the CP/M switches are the upper-case set:

| Switch | Meaning |
|--------|---------|
| `-O <output>` | output file (default `A.COM`) |
| `-P` | run the peephole optimizer |
| `-C` | compile and assemble only, keep `.o` |
| `-S` | compile only, keep `.s` |
| `-S<drive>[<user>]` | system include (`<...>`), e.g. `-SD7:` |
| `-I<drive>[<user>]` | user include (`"..."`), e.g. `-ID7:` |
| `-9` | 9-character symbols |
| `-D<name>[=val]` | define a macro |
| `-l<lib>` | link with a library |

CP/M file names can name a drive and a user area: `FILE`, `D:FILE`, `D7:FILE`
and `7:FILE`. The user number is global BDOS state re-applied per file call;
`libcpm` keeps the user with each open file. See
[`src/libcpm/README`](src/libcpm/README).

The current CP/M image sizes are:

```
cpp.com   45,809      c0.com   46,105      c1.com   55,563
peep.com  38,658      asz.com  34,501      ld.com   30,113
ccc.com   33,827
```

`c1` is the tight one: its rule table is the compact form, and the CP/M
build sizes its ledgers for the image rather than for a convenient host.
CP/M 2.2 is not supported: it lacks last-record byte counts and BDOS 47
chaining, and its 56K-class TPA is below the measured self-host requirement
(`c0` and `c1` already fail on their worst-case sources).

## Code size and memory baseline

The compiler is kept under a static-image and self-host memory budget as well
as a correctness gate. [`BASELINE.md`](BASELINE.md) records the original
measurements, each optimization pass, and the cumulative comparison. Across
the four passes and the assembler and linker, the six target images fell from
273,591 to 228,432 bytes (-45,159, -16.5%), and the worst-case pass footprints
fell from 238,249 to 205,779 bytes (-13.6%). Every measured reduction kept the
affected pass or tool's output and diagnostics byte-identical.

| Target | Baseline image | Current | Change |
|--------|---------------:|--------:|-------:|
| `pass0` | 49,946 | 43,267 | -6,679 (-13.4%) |
| `c0` | 47,875 | 43,785 | -4,090 (-8.5%) |
| `c1` | 57,298 | 52,606 | -4,692 (-8.2%) |
| `peep` | 49,291 | 35,202 | -14,089 (-28.6%) |
| `asz` | 36,380 | 27,117 | -9,263 (-25.5%) |
| `ld` | 32,801 | 26,455 | -6,346 (-19.3%) |

The CP/M tool images also shrank: `asz.com` from 38,450 to 34,501 bytes and
`ld.com` from 35,726 to 30,113 bytes. The 62K CP/M 3 TPA remains the
self-host floor.

## Ancillary tools

The compiler is not usable without the object toolchain. `src/tools` builds
the host and target copies from the same sources.

| Tool | Role |
|------|------|
| `ccc` | driver: runs the passes, `peep`, `asz` and `ld`; owns temporaries and diagnostics |
| `asz` | Z80 assembler: relocatable `.o`, `-9`/`-m`, `-l` listing, `jp`→`jr` relaxation, `.abi` convention bits |
| `ld` | linker: `-r` relocatable output (chunked on CP/M), `-X` raw image, `-A<image>` image symbols, `-s`, `-9`, `-Ttext`/`-Tdata`/`-Tbss`, `-L`/`-l` |
| `nm` | symbol table, hex dump, disassembly, relocations, relocatable-source output |
| `ar` / `wslib` | archive librarian: `ar`/`mxar` write v7 archives; `wslib` is the older Whitesmiths librarian kept for the native Micronix root |
| `size` | text/data/bss report; `mxsize` is the host copy |
| `astpp` | AST pretty printer (host debugging aid) |
| `xdump` | `.x` lexeme stream renderer |
| `cpm3` | CP/M 3 simulator used by `selfcheck` and `selfhost` |
| usersim | Micronix user-mode simulator; `tests/sim` must point at it |

The object format is Whitesmith's: a 16-byte header, little-endian text/data
sizes, a symbol table with 15- or 9-character names, and relocation records.
Archives are v7 `ar` format. See [`src/tools/WS.md`](src/tools/WS.md),
[`src/tools/ASZ.md`](src/tools/ASZ.md) and
[`src/tools/LD.md`](src/tools/LD.md).

The build generators are not installed: `mkkw` (keyword table), `mkruleidx`
(rule index), `makedebug.sh` (`dbgtags.c`/`debug.h`), and the `mkkw`/`ruleidx`
steps run by the makefiles.

## Library structure

There is one C library source, split so each target pays only for what it
uses. The host cross compiler and the two natives build `libc.a` from the
same sources; the target layer differs.

| Source | Archive | Contents |
|--------|---------|----------|
| `src/libc` | `libc.a` | the pure C library: string, ctype, malloc/free, qsort, `_doprnt`/`_doscan`, `sprintf`/`sscanf`, the `q*` long helpers, and the frame helpers `fent*`/`fex*`, `tramp*`, `rcsv` |
| `src/libu` | `libu.a`, `crt0.o` | Micronix: `rst 08h` syscall wrappers, `_exit`, `crt0`, and the FILE layer (`fopen`, `printf`, `fgetc`, `fputc`, `cleanup`) |
| `src/libcpm` | `libcpm.a`, `libcpmp.a`, `crtcpm.o` | CP/M: the full runtime with stdio and drive/user file names, and the minimal pass-only runtime |
| `src/libfloat` | `libfloat.a` | software floating point and float-aware formatted I/O; pass0 lowers `float`/`double` operators to helpers, format from `float.s`; link with `-lfloat` |
| `src/ccclib` | `libccc.a` | `fmtstr`, `fmtlong`, `libutil`: shared by every pass and tool |
| `src/include` | — | target headers for the Micronix/generic side |
| `src/cpm/include` | — | CP/M headers; `stdio.h` is the CP/M FILE layout (`_NFILE`, `_IOBINARY`, five-field FILE) |

`libc.a` is deliberately **not** a Unix C library. The FILE layer is not in
it: `libu` provides the Micronix FILE layer, `libcpm` the CP/M one, and the
compiler passes link neither. That is what lets `c0` and `c1` link the
minimal `libcpmp.a` on a 62K TPA while the driver and tools link the full
`libcpm.a` and still open files by drive and user.

The install trees are separate because each target has its own runtime. The
host cross compiler links `desthost/lib`; `destmicronix/lib` and
`destcpm/lib` are the native roots. The C ABI is target-independent, but the
system-call and FILE layers are not, and one archive cannot serve all three.

### Long arithmetic and frame helpers

The 32-bit helpers live in `libc.a` under the `q*` prefix: `qadd`, `qsub`,
`qmul`, `qdiv`, `qcmp`, `qld`, `qst`, `qshl`, `qsar`, `qshr`, and the rest.
The convention is documented in [`src/libc/QLONG.md`](src/libc/QLONG.md):
a long lives in `HL':HL`, the second in `DE':DE`, and `exx` does not touch
the flags. The frame helpers are `fent*`/`fex*`, used by every compiled
function; their layout is in [`src/pass2/STACK.md`](src/pass2/STACK.md).

## Calling conventions

The ccc convention puts a word first argument in `HL`, a byte first argument
in `A`, keeps `IY` as the frame pointer, and uses `libc.a`'s `q*` long
helpers.

### Arguments

- A **word** first argument travels in `HL`; a **long** first argument in
  `HL':HL`.
- A **byte** first argument travels in **`A`**, not `HL`. The callee's
  `fenterb` entry moves `A` to `L` and spills the word slot at `(iy+4)`, so
  the body reads the parameter where the frame layout says it is. A byte
  **return** is in `A`.
- Every argument after the first is **pushed right-to-left** before the call.
  A byte after the first is a word on the stack, the value in its low byte;
  it is not passed in `A`.
- A long on the stack is pushed low word first, so its high word lands at the
  lower address, the way a long lies in memory.
- The caller drops only what it pushed. The callee's spill of the first
  argument is the callee's and is discarded by the exit helper.
- An indirect call with arguments evaluates the address after the pushed
  arguments, parks it on the stack, evaluates the first argument into `HL`
  (or into `A` when the callee's first parameter is a byte), then pops the
  address into `DE` and goes through `trampde` (`push de / ret`). A
  zero-argument indirect call goes through `tramp` (`jp (hl)`).

The first argument is evaluated last, immediately before the call, because
the expression result is already in `HL` — or in `A` for a byte, and in
`HL':HL` for a long. That is the point of the convention: `f(g(x))` costs two
calls and no stack traffic, and a long first argument is already in
`HL':HL`.

### Return values

| Type | Location |
|------|----------|
| byte | `A` |
| word | `HL` |
| long | `HL':HL`, high word in `HL'` |

A word or long return is assigned to `HL`/`HL':HL`; a byte return is left in
`A`. The `fex*` helpers preserve `A` through the shadow `A`, so a byte return
survives the epilogue.

### The frame

`IY` is the frame pointer. `IX` is left free for the code generator as a
pointer register variable; the frame pointer is not `IX`, and both index
registers are not saved.

```
High addresses
    +--------------------+
    | arg N              |  IY + 4 + ...
    | ...                |
    | arg 1              |  IY + 4
    +--------------------+
    | return address     |  IY + 2
    +--------------------+
    | saved IY           |  IY + 0   <- IY points here
    +--------------------+
    | scalar area        |  IY - 1 .. IY - savebase
    |  (locals reached   |
    |   by (iy+d))       |
    +--------------------+
    | saved BC           |  IY - savebase - 2   (if used)
    | saved IX           |  IY - savebase - 4   (if used)
    +--------------------+
    | arrays and the     |  reached by 16-bit arithmetic,
    | rest of the frame  |  not by (iy+d)
    +--------------------+  <- SP
Low addresses
```

The order is deliberate: the frame pointer, then the scalar area, then the
callee saves just under it, so the saves stay inside the 7-bit `(iy+d)`
window; the bulk — arrays and large locals — goes last, where the addresses
are computed with 16-bit arithmetic anyway. `pass1` computes `savebase` and
puts it in the `AST_FUNC` header; `pass2` emits it as the word after the
prologue call.

### Prologue and epilogue

The whole prologue is one call and a word:

```asm
_foo::
	call	fentb
	.dw	-4          ; -savebase
	ld	hl,-200     ; only if there is more frame below the saves
	add	hl,sp
	ld	sp,hl
```

The helper is chosen by what has to be saved, crossed with what the first
argument is. The `b`/`w`/`q` variants spill the first argument into its
`(iy+4)` slot as part of frame setup: `fenterb` moves `A` to `L` and then the
word spill; `w` spills `HL`; `q` spills `HL':HL`. A function with parameters
costs the same prologue it always did:

| Saves | no args | byte first arg | word first arg | long first arg |
|-------|---------|----------------|----------------|----------------|
| BC and IX | `fentbx` | `fentbxb` | `fentbxw` | `fentbxq` |
| IX only | `fentx` | `fentxb` | `fentxw` | `fentxq` |
| BC only | `fentb` | `fentbb` | `fentbw` | `fentbq` |
| neither, scalar area | `fentn` | `fentnb` | `fentnw` | `fentnq` |
| neither, no scalar area | `fenter` | `fenterb` | `fenterw` | `fenterq` |

The `w` family also guarantees that `HL` reaches the body intact and equal
to `(iy+4)`, which is what lets `peep` delete a reload of the first
parameter. The epilogue mirrors it:

| Restores | no args | word first arg | long first arg |
|----------|---------|----------------|----------------|
| IX and BC | `fexbx` | `fexbxw` | `fexbxq` |
| IX only | `fexx` | `fexxw` | `fexxq` |
| BC only | `fexb` | `fexbw` | `fexbq` |
| neither | `jp fexit` | `jp fexitw` | `jp fexitq` |

A byte first argument uses the **word** column: the `b` entry spills a
two-byte slot, so the exit is the `w` form (`fexbxw`, `fexbw`, ...).

Every `return` is a `jp` to the function's own exit label. The `fex*` helpers
unwind themselves, so no `jp fexit` follows. The `w`/`q` exit discards the
spilled first argument, carrying the return address over it in `DE`; `DE` is
dead at every return.

**BC is always saved.** The register-variable homes are callee-saved, but
that is not the whole reason: the code generator also uses BC as scratch in
functions with no BC variable (`ld bc,4`, `ld c,l / ld b,h`), in most of the
tree. Since the caller no longer saves BC around a call, the callee has to.
`IX` is saved only when it is used.

### Register variables

| Register | Type | Assigned to |
|----------|------|-------------|
| `B` | byte | a byte local |
| `C` | byte | a byte local |
| `BC` | word | the word local with the highest reference count |
| `IX` | pointer | the pointer with the most field accesses |

Register variables consume no frame space. `pass1` decides; see
[`src/pass1/PHASE2.md`](src/pass1/PHASE2.md). The callee saves the register
homes in its prologue and restores them in its epilogue; a caller never writes
`push bc` around a call.

### Hand-written assembly

The rules in [`src/RUNTIME.md`](src/RUNTIME.md) and
[`src/RESTRICTIONS.md`](src/RESTRICTIONS.md) apply to every routine a compiled
program can call:

- A routine that uses BC as scratch **saves it itself, on the real stack**,
  and restores it before every `ret`. Never in a static: recursion and
  `longjmp` tread on it.
- Read the arguments where they lie: the first is in `HL`, the rest at
  `2`, `4`, ... from `SP`. Do not pop into BC before saving it.
- A routine that runs its body in the shadow set needs nothing — `exx` puts
  the caller's BC out of reach. `bmove` is the example.
- The arithmetic helpers (`amul`, `adiv`, `ldiv`, `amod`, `lmod`) are the
  exception: they take their second operand in `DE` and clobber BC, and the
  rules that name them carry `$[`/`$]` to save where needed.
- A `q*` long routine follows the `HL':HL`/`DE':DE` convention; BC is not
  free to it, and it saves BC on the stack if it needs it.

### Varargs

There is no `...` in the language the tree compiles. The pattern is K&R:

```c
printf(f, a)
	char *f;
	int a;
{
	return (_doprnt(stdout, f, &a));
}
```

`_doprnt` walks upward from `&a`, the address of the **second** parameter.
The first argument's spill lands arg 1 in its old slot, so the memory from
`&f` upward is byte-for-byte what it was before the `HL` convention. The
`printf`/`scanf` family needs no special case.

### The long convention

A long is in `HL':HL` and a second long in `DE':DE`. `exx` exchanges the
main and shadow halves without touching the flags, so a carry survives it:

```
	add	hl,de		; low words
	exx
	adc	hl,de		; high words
	exx
```

`qadd`, `qsub`, `qmul`, `qdiv`, `qcmp`, `qld`, `qst` and the rest live in
`libc.a`. Their operands are registers, not the stack; `BC` is not free.
See [`src/libc/QLONG.md`](src/libc/QLONG.md).

### Do not mix conventions

A routine built for one byte/long convention must not be linked with objects
built for another. The tree's own objects are all ccc objects: `libc.a`,
`libu.a`, `libcpm.a`, `libcpmp.a` and `libccc.a` are built together, and the
byte/word/long rules above are the only convention in play.

## The linker hack: call-site convention markers

The Z80 has one ordinary call opcode (`call nn`, `0xCD`). It does not encode
whether the callee's first argument is a word in `HL` or a byte in `A`, nor
whether the return is a word in `HL` or a byte in `A`. The assembler, when
it sees a call to an external symbol, may not yet know the callee's choice;
the linker is the first place that does.

The tree solves that by **using three condition codes that are never real
call conditions for this compiler** as markers:

| Opcode | Mnemonic | Convention |
|--------|----------|------------|
| `0xCD` | `call nn` | arg16/ret16 — the ordinary ccc ABI: first arg in `HL`, return in `HL` |
| `0xE4` | `call po` | arg8/ret8 — first byte arg in `A`, byte return in `A` |
| `0xEC` | `call pe` | arg8/ret16 — first byte arg in `A`, word return in `HL` |
| `0xF4` | `call p` | arg16/ret8 — first arg in `HL`, byte return in `A` |

The two bits are the same ones recorded in the object symbol's flag byte:
`SF_ARG8` (`0x10`) and `SF_RET8` (`0x20`). A function declares its
convention with the assembler directive

```
	.abi	_name,3		; 3 = arg8|ret8: c in A, answer in A
```

and the assembler puts the bits in the object symbol. `fputc.s`'s
hand-written call is the live example:

```asm
flush:
	push	iy		; the file argument
	ld	a,c		; the character rides in A
	call	pe,__flsbuf	; arg8: the marked call, ld makes it call nn
	pop	de		; the argument off again
	jr	done
```

The assembler handles two cases:

- **A local target** is resolved in the object. The assembler can read the
  callee's bits right there, check the marker against them, and emit an
  ordinary `call nn` on a match. A marker left in a local call would become a
  real `call po`/`pe`/`p` at run time, so it must not survive. A local
  ordinary call to a callee that declared a different convention is a
  diagnostic too.
- **An external target** is emitted as the marker conditional call. The
  linker reads the relocation, sees the opcode, looks up the callee's
  `SF_ARG8`/`SF_RET8` bits, and checks them when the definition carries
  them. A mismatch is a link error; a positive marker is rewritten to
  `0xCD` in any case.

The real conditional calls the compiler and the hand-written code use —
`call nz` (`0xC4`), `call z` (`0xCC`), `call nc` (`0xD4`), `call c` (`0xDC`),
`call m` (`0xFC`) — are checked against the ordinary convention and left as
they are; they are not markers. `po`, `pe` and `p` are reserved.

A plain `-r` link **preserves** symbol markers, because the callee may be in
another module and the final link can still check it. A `-Sdata`/`-Stext`
fold must swizzle a marker it sees: the folded code will live in a segment
the final link will not scan as text. A local marker is always swizzled,
because the object carries no symbol entry for the callee to check.

A definition without ABI bits is the ordinary convention. A byte-first
argument function carries `SF_ARG8`, a byte-return function `SF_RET8`, and
the assembler records both from the `.abi` directive. A call to a byte-first
function carries the matching marker (`call po`/`pe`/`p`); the linker checks
the definition and lowers the marker to `call nn`. `fputc.s`'s
`call pe,__flsbuf` is the in-tree example. The byte-in-`A` convention is the
C ABI for `char`, not a second ABI.

The compiler implements this end to end.  pass1 marks a call whose first
parameter is an 8-bit scalar, pass2 lands that argument in `A` and marks the
call, and every function definition carries its own `.abi` bits.  The
assembler records the bits from `.abi` and the linker checks the marker
against them, then lowers the marker to `call nn`.  Host, Micronix and CP/M
builds of the compiler all emit the same form.

## Prerequisites

The tree builds on a POSIX host. The host tools are built with `gcc -m32`:
the compiler's own pointers are the width its `int` is, and the tree checks
the host and Z80 builds for identical output. A 64-bit build of these sources
is a different program.

| Requirement | Why |
|-------------|-----|
| `gcc` with 32-bit support (`gcc-multilib` / `libc6-dev-i386` on Debian/Ubuntu, or the equivalent) | the host compiler, passes, tools and simulators |
| GNU `make` | all builds |
| system `ar` | the host `libccc.a` in `src/ccclib`; target archives use the tree's `mxar` |
| POSIX shell and coreutils (`cp`, `mkdir`, `ln`, `rm`, `find`, `sort`) | install and build recipes |
| `sed`, `grep`, `awk` | generated `error.h`, `enumlist.h`, `kwtab.c`, `dbgtags.c`, and size reports |
| `python3` | `tests/run`, `tests/gen`, cpp langtest, rule coverage, `selfhost`'s `.n` check, and `src/cpm3/selfbuild.py` |
| `valgrind` (optional) | `make valgrind` |
| a CP/M 3 simulator with SUBMIT/BDOS 47 | `src/cpm3/selfbuild.py`; defaults to `~/bin/vcpm`, `VCPM=...` overrides |
| a Micronix usersim at `tests/sim` | `selfhost LEGS=mx`, `tests/gen sim`, `tests/run ccc`; the tree does not build the usersim |
| `git` (optional) | cloning and updating the tree only |

The in-tree CP/M simulator, `src/cpm3/cpm3`, is built by `make -C src/cpm3`
and is used by `selfcheck` and `selfhost`, which run the passes directly.
The full driver/tools self-build runs the driver's SUBMIT/BDOS 47 chain, so
it uses `vcpm` (or another CP/M 3 simulator with that chain).

The `tests/sim` symlink in a working tree points at a Micronix usersim. It
is tree-external: the simulated Micronix legs need it, the CP/M-only legs do
not.

## Build process

The build is layered, and the order is forced. The target runtime is compiled
by the host compiler; the native compiler images are compiled by the host
cross compiler; the native compiler then rebuilds itself.

### 1. Host cross compiler — Linux

```bash
make            # host cross compiler + Z80 runtime (src all)
make host       # layer 1 only: host binaries
make target     # layer 2 only: Z80 runtime; depends on host
```

**Layer 1 — `make host`.** Builds with the host `gcc -m32`:

```
ccclib (host libccc.a) → cpp → pass1 → pass2 → peep → tools
```

The tools are `asz`, `mxld`, `mxar`, `mxnm`, `mxsize`, `ccc` and `astpp`.
The results are installed in:

```
desthost/bin        ccc, mxar, mxnm, mxsize, xdump
desthost/libexec    pass0, c0, c1, peep, asz, mxld, astpp
```

**Layer 2 — `make target`.** Builds the Z80 runtime *with the compiler
layer 1 just produced*, in this order:

```
include → ccclib (z80) → libc → libu → libfloat → libcpm
```

It installs the archives and startup objects in `desthost/lib`:

```
libc.a  libu.a  libcpm.a  libcpmp.a  libccc.a  libfloat.a
crt0.o  crtcpm.o
```

and the target headers in `desthost/usr/include` and the flat layout in
`desthost/lib/include`. `make` runs both layers; `make install` is the tree
walk, and `make sysinstall` (with `DESTDIR`/`SUDO=` as needed) copies
`desthost` onto `PREFIX`.

The result is the host cross compiler: `desthost/bin/ccc`, the passes in
`desthost/libexec`, the runtime in `desthost/lib`. It defaults to `-mnix`
and takes `-cpm` for a CP/M `.com`.

### 2. Native Micronix compiler

```bash
make -C src micronix
```

This depends on `all` (host + target), because the host cross compiler is
the bootstrap. For each directory in `MXDIRS` (`cpp`, `pass1`, `pass2`,
`peep`, `tools`) it runs `mx-install`, which invokes
`desthost/bin/ccc -m micronix -O` and installs into `destmicronix`:

```
destmicronix/bin        ccc, nm, size, wslib
destmicronix/libexec    pass0, c0, c1, peep, asz, ld
destmicronix/lib        libc.a, libu.a, libcpm.a, libcpmp.a,
                        libccc.a, libfloat.a, crt0.o, crtcpm.o
destmicronix/include    Micronix target headers
destmicronix/usr/include
destmicronix/lib/include  flat headers + CP/M stdio overlay for -cpm
```

Copy `destmicronix` onto a Micronix filesystem; the driver is
`destmicronix/bin/ccc`. It defaults to `-mnix` and produces `.mx` images.
`-cpm` cross-builds a CP/M `.com` from the CP/M runtime and headers in
`destmicronix/lib`; the host cross compiler is the usual CP/M builder.

The `selfhost` Micronix leg (`LEGS=mx`) runs these images under `tests/sim`
and compares their output with the host.

### 3. Native CP/M compiler

```bash
make -C src cpm
```

This depends on `all` too. The host cross compiler builds the four passes
and three tools as raw `.com` images with `-m cpm -O`, `-DCCC -DCPM`, and
the CP/M headers from `destcpm/include`:

```
cpp    → cpp.com and pass0.com
pass1  → c0.com                 (links libcpmp)
pass2  → c1.com                 (links libcpmp)
peep   → peep.com
tools  → asz.com, ld.com, ccc.com   (link the full libcpm)
```

`make target` has already installed the CP/M runtime and headers:

```
destcpm/lib      libc.a, libcpm.a, libcpmp.a, libccc.a, libfloat.a, crtcpm.o
destcpm/include  CP/M headers and the generic target headers
```

The result is a flat CP/M distribution: no directories, 8.3 names, the
driver `ccc.com`, the passes `pass0.com`/`c0.com`/`c1.com`/`peep.com`, the
tools `asz.com`/`ld.com`, and the libraries and startup object above.

Copy `destcpm` to CP/M media. `ccc.com` writes `CCC.SUB` and chains to
`SUBMIT`; the CCP folds the command line to upper case, so the switches are
the upper-case set. The passes run in a 62K TPA: `c0` and `c1` link the
minimal `libcpmp.a`, while the driver and the tools link the full
`libcpm.a`.

The native images are what `selfcheck`, `selfhost` and `selfbuild.py`
exercise. `selfcheck` and `selfhost` run them under the in-tree `cpm3`;
`selfbuild.py` runs the full driver/SUBMIT chain under `vcpm`.

## Testing

```bash
make test                       # host tools and parser smoke tests
make -C tests/run               # runtime correctness: native vs ccc
make prodtest                   # production coverage; needs tests/sim
make regression                 # cpp byte-exact baseline
make footprint                  # pass memory floor + host/native parity
make selfhost                   # cross-target self-host check (mx + cpm)
make valgrind                   # optional, needs valgrind

make -C src/cpm3                # build the in-tree CP/M 3 simulator
make -C src selfcheck           # CP/M passes under cpm3, vs the host
make -C src sizecheck           # text/data/bss for the four passes
```

The smaller CP/M self-host check runs the compiler's own sources at 62K and
compares every intermediate with the host:

```bash
cd src/cpm3
TPA=0xf900 LEGS=cpm ./selfhost.sh
```

The full CP/M self-build is stronger. It builds a flat CP/M drive from
`destcpm`, runs the CP/M driver and tools under `vcpm`, and compiles the
entire compiler source twice. The second generation must be byte-for-byte
the first:

```bash
python3 src/cpm3/selfbuild.py
```

`selfbuild.py` keeps its work directory with `-k`, and takes `VCPM=` for a
simulator that is not `~/bin/vcpm`. `selfhost.sh` takes `LEGS=mx`, `LEGS=cpm`
or both (the default), `TPA=0xf900` for the 62K CP/M figure, and `-k` to keep
its work directories.

`make sizecheck` reports the footprint of each pass. The CP/M images are
sized for a 62K TPA; the host and Micronix native builds are not under the
same ceiling, but the sources are written as if they were.

## Tree map

```
src/cpp            pass0: preprocessor, lexer, normalizer
src/pass1          c0: parser/analyzer, AST emission
src/pass2          c1: code generator, rule table
src/peep           peephole optimizer
src/ccclib         libccc.a: fmtstr, fmtlong, libutil
src/libc           libc.a: pure C library, q* long helpers, frame helpers
src/libu           libu.a + crt0.o: Micronix syscalls, FILE layer
src/libcpm         libcpm.a / libcpmp.a + crtcpm.o: CP/M runtime
src/libfloat       libfloat.a: software float, float-aware formatted I/O
src/tools          asz, ld, nm, ar, size, ccc, astpp
src/include        target headers (Micronix/generic)
src/cpm/include    CP/M headers, CP/M FILE layout
src/cpm3           CP/M 3 simulator, selfcheck/selfhost/selfbuild
desthost           host cross compiler, Z80 runtime, host object tools
destmicronix       native Micronix system root
destcpm            CP/M distribution
tests              test suites and simulators
attic              obsolete code, kept for reference
```

## Further reading

| Document | Covers |
|----------|--------|
| [`BASELINE.md`](BASELINE.md) | measured pass/tool image sizes, dynamic memory, and optimization results |
| [`src/HLARG.md`](src/HLARG.md) | first argument in `HL`, the `fent*w`/`fex*w` helpers, `trampde` |
| [`src/LONGREGS.md`](src/LONGREGS.md) | `HL':HL` and `DE':DE`, the `q*` helpers, why the old long marshalling went |
| [`src/pass2/STACK.md`](src/pass2/STACK.md) | frame layout, prologue/epilogue tables, register variables |
| [`src/libc/QLONG.md`](src/libc/QLONG.md) | the 32-bit register convention |
| [`src/RESTRICTIONS.md`](src/RESTRICTIONS.md) | the language subset, the BC-saving invariant, codegen-friendly habits |
| [`src/RUNTIME.md`](src/RUNTIME.md) | runtime layout, the hand-written assembly rules, float support |
| [`src/libcpm/README`](src/libcpm/README) | CP/M drive/user file names, include mapping |
| [`src/libu/README.md`](src/libu/README.md) | Micronix syscalls and `_fdpos` position tracking |
| [`src/tools/WS.md`](src/tools/WS.md) | the object file and archive formats, relocation encoding |
| [`src/tools/ASZ.md`](src/tools/ASZ.md) | assembler syntax, instruction set, `.abi` |
| [`src/tools/LD.md`](src/tools/LD.md) | the linker's layout and relocation rules |
| [`src/pass1/PASS1.md`](src/pass1/PASS1.md) | c0's two-phase parser and span loop |
| [`src/pass2/README.md`](src/pass2/README.md) | c1's rewrite engine and rule table |
| [`src/cpp/CPP.md`](src/cpp/CPP.md) | cpp's lexer, macros, normalizer |
| [`src/cpm3/README.md`](src/cpm3/README.md) | the CP/M 3 simulator and the self-host checks |

## License

The assembler is extensively modified from TRASM by Gavin Tersteeg and is
under GPL3.0; see [`src/tools/README.md`](src/tools/README.md) and the source
headers. The rest of the tree carries its own notices in the files.
