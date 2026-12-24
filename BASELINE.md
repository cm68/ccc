# Compiler Memory Baseline

Measured on 2026-12-22 from branch `smaller` at commit `fc8dd97`, using the
native Micronix compiler passes built by the ccc tree (`destmicronix/libexec/`)
and the Micronix user-mode simulator (`tests/sim`) with `-S` process accounting.
The optimization passes below were completed on branch `smaller` through
commit `92d4cbd`; the cumulative comparison at the end records every final
delta against this baseline.

## Method

The measurement runs every pass over the compiler's own 59 C sources:

- `src/cpp`: 18 sources
- `src/pass1`: 26 sources
- `src/pass2`: 10 sources
- `src/peep`: 5 sources

For each source, the full pass chain is run under usersim:

```text
/bin/pass0 -DCCC -iinc -I<source-dir> -Ilib -Iinc -o s <source-dir>/<file>.c
/bin/c0 s.x s.ast s.dat
/bin/c1 s.ast s.dat s.s
/bin/peep s.s s.p
```

Headers are staged beside the sources (`inc` from `src/include`, `lib` from
`src/ccclib`, and each pass directory's own headers). Sources whose `.ast` is
empty are not passed to `c1`/`peep`.

For each pass, the worst case is the source with the largest usersim `total`
(equivalently the smallest `gap`). Usersim reports:

- `stack`: grown stack bytes
- `heap`: grown break/heap bytes
- `total`: `stack + heap`, dynamic memory used by the pass
- `gap`: free bytes remaining between the break and the stack low-water mark

Static image size is `text + data + bss` from `mxsize` on the corresponding
native pass binary. `Peak` is `image + total` (an approximate pass footprint;
it excludes the 0x100 load offset and initial argument/stack overhead).

## Worst-case result per pass

| Pass | Worst-case source | Source bytes | Image (text+data+bss) | Stack | Heap | Dynamic total | Gap | Peak |
|------|-------------------|-------------:|----------------------:|------:|-----:|--------------:|----:|-----:|
| `pass0` | `src/pass2/rewrite.c` | 37,203 | 49,946 | 832 | 10,373 | 11,205 | 4,042 | 61,151 |
| `c0` | `src/pass2/lower.c` | 110,047 | 47,875 | 1,077 | 10,836 | 11,913 | 5,455 | 59,788 |
| `c1` | `src/pass1/fold.c` | 18,533 | 57,298 | 861 | 2,048 | 2,909 | 5,036 | 60,207 |
| `peep` | `src/pass2/rewrite.c` | 37,203 | 49,291 | 1,112 | 6,700 | 7,812 | 8,148 | 57,103 |

## Static image vs dynamic memory

Static code and data dominate every pass. The linked images use most of the
64K address space before any stack or heap is touched:

| Pass | Text | Data | BSS | Static image | Dynamic worst | Peak | Static share of peak | Image share of 64K |
|------|-----:|-----:|----:|-------------:|--------------:|-----:|---------------------:|-------------------:|
| `pass0` | 44,356 | 5,590 | 0 | 49,946 | 11,205 | 61,151 | 81.7% | 76.2% |
| `c0` | 44,802 | 3,073 | 0 | 47,875 | 11,913 | 59,788 | 80.1% | 73.1% |
| `c1` | 38,782 | 18,516 | 0 | 57,298 | 2,909 | 60,207 | 95.2% | 87.4% |
| `peep` | 34,262 | 15,029 | 0 | 49,291 | 7,812 | 57,103 | 86.3% | 75.2% |

Across the four passes, static images are **204,410 of 238,249 bytes
(85.8%)** of the aggregate worst-case footprint.

`c1` is the extreme case: its 57,298-byte static image is 95.2% of its
60,207-byte peak and occupies 87.4% of the 64K address space, leaving only
about 8.2K for stack, heap, and gap. Its largest single item is the pattern
table in `rules.o`:

| `c1` object | Text | Data | BSS | Total |
|-------------|-----:|-----:|----:|------:|
| `lower.o` | 17,174 | 1,491 | 2 | 18,667 |
| `rules.o` | 0 | 13,590 | 0 | 13,590 |
| `rewrite.o` | 6,550 | 713 | 2 | 7,265 |
| `parseast.o` | 4,473 | 899 | 465 | 5,837 |
| `astio.o` | 2,756 | 91 | 322 | 3,169 |
| `expr.o` | 2,259 | 6 | 8 | 2,273 |
| `label.o` | 1,666 | 0 | 0 | 1,666 |
| `match.o` | 1,262 | 18 | 0 | 1,280 |
| `pass2.o` | 636 | 343 | 4 | 983 |
| `ruleidx.o` | 0 | 446 | 0 | 446 |

These are the `pass2` objects only; the linked `c1` image also contains code
and data from `libccc`, `libc`, and `libu`.

`rules.o` alone is 13,590 bytes of pure data—the largest single item in
`c1`—and with `ruleidx.o` accounts for 14,036 bytes (24.5% of the 57,298-byte
image). By contrast, `c1`'s worst-case dynamic working set is only 2,909
bytes. For `c1`, shrinking the pattern tables and generated code is much more
valuable than reducing stack/heap use.

## Totals

| Measure | Bytes |
|---------|------:|
| Sum of pass static images | 204,410 |
| Sum of worst-case dynamic totals (`stack + heap`) | 33,839 |
| Sum of worst-case peak footprints (`image + total`) | 238,249 |
| Maximum single-pass peak footprint | 61,151 (`pass0` on `rewrite.c`) |
| Tightest remaining gap | 4,042 (`pass0` on `rewrite.c`) |

The passes execute separately, so the largest simultaneous footprint is
61,151 bytes (`pass0` on `rewrite.c`); the 238,249-byte sum is the aggregate
across all four pass images and their worst-case working sets.

## Pass0 optimization result

After the pass0 size pass on branch `smaller`:

| Metric | Baseline | Optimized | Change |
|--------|---------:|----------:|-------:|
| pass0 static image | 49,946 | 44,979 | -4,967 (-9.9%) |
| pass0 text | 44,356 | 39,220 | -5,136 |
| pass0 data | 5,590 | 5,759 | +169 |
| worst pass0 dynamic (`pass2/rewrite.c`) | 11,205 | 10,679 | -526 |
| worst pass0 stack | 832 | 306 | -526 |
| worst pass0 gap | 4,042 | 9,535 | +5,493 |
| worst pass0 peak (image + dynamic) | 61,151 | 55,658 | -5,493 |

The peak calculation uses the linked image size above plus the worst-case
dynamic total. The other passes' baseline numbers are unchanged; only pass0
was modified in this pass.

## Pass0 second optimization pass

After a further pass0-only pass on branch `smaller`:

| Metric | Baseline | Previous pass0 | Current | Change vs baseline |
|--------|---------:|---------------:|--------:|-------------------:|
| pass0 static image | 49,946 | 44,979 | 44,150 | -5,796 (-11.6%) |
| pass0 text | 44,356 | 39,220 | 38,391 | -5,965 |
| pass0 data | 5,590 | 5,759 | 5,759 | +169 |
| worst pass0 dynamic (`pass2/rewrite.c`) | 11,205 | 10,679 | 10,698 | -507 |
| worst pass0 stack | 832 | 306 | 325 | -507 |
| worst pass0 gap | 4,042 | 9,535 | 10,345 | +6,303 |
| worst pass0 peak (image + dynamic) | 61,151 | 55,658 | 54,848 | -6,303 |

## Pass0 third optimization pass

After a pass0-only filter-architecture simplification on branch `smaller`:

| Metric | Baseline | Previous pass0 | Current | Change vs baseline |
|--------|---------:|---------------:|--------:|-------------------:|
| pass0 static image | 49,946 | 44,150 | 43,267 | -6,679 (-13.4%) |
| pass0 text | 44,356 | 38,391 | 37,508 | -6,848 |
| pass0 data | 5,590 | 5,759 | 5,759 | +169 |
| worst pass0 dynamic (`pass2/rewrite.c`) | 11,205 | 10,698 | 10,698 | -507 |
| worst pass0 stack | 832 | 325 | 325 | -507 |
| worst pass0 gap | 4,042 | 10,345 | 11,228 | +7,186 |
| worst pass0 peak (image + dynamic) | 61,151 | 54,848 | 53,965 | -7,186 |

This pass unified interned-name lookups, made the shared token queue linear
with in-place compaction instead of ring rotation, replaced first-call buffer
initializers with one-shot initialization, shared token-array scans and
range pushes, and inlined filter helpers that had only one caller. Static
behavior and worst-case dynamic usage are unchanged; only the image shrank.

## Pass1 parser optimization pass

After a pass1-only size pass on branch `smaller`, keeping the parser's
`.ast`, `.dat` and appended `.nam` outputs byte-identical on all 59 compiler
sources:

| Metric | Baseline | Current | Change vs baseline |
|--------|---------:|--------:|-------------------:|
| c0 static image | 47,875 | 44,813 | -3,062 (-6.4%) |
| c0 text | 44,802 | 41,772 | -3,030 |
| c0 data | 3,073 | 3,041 | -32 |
| worst c0 dynamic (`pass2/lower.c`) | 11,913 | 11,495 | -418 |
| worst c0 stack | 1,077 | 659 | -418 |
| worst c0 gap | 5,455 | 8,935 | +3,480 |
| worst c0 peak (image + dynamic) | 59,788 | 56,308 | -3,480 |

The pass removed dead parser helpers, shared repeated expression/declaration
checks and emission fragments, narrowed byte-sized state and predicate
returns, simplified list and constant construction paths, and inlined only
single-site helpers where the measured target text shrank. Pass0 was not
changed.

## Pass1 parser second optimization pass

After a second pass1-only iteration on branch `smaller`, again keeping all 59
compiler sources' `.ast`, `.dat` and `.nam` outputs byte-identical:

| Metric | Baseline | Previous pass1 | Current | Change vs baseline |
|--------|---------:|---------------:|--------:|-------------------:|
| c0 static image | 47,875 | 44,813 | 44,107 | -3,768 (-7.9%) |
| c0 text | 44,802 | 41,772 | 41,091 | -3,711 |
| c0 data | 3,073 | 3,041 | 3,016 | -57 |
| worst c0 dynamic (`pass2/lower.c`) | 11,913 | 11,495 | 11,495 | -418 |
| worst c0 stack | 1,077 | 659 | 659 | -418 |
| worst c0 gap | 5,455 | 8,935 | 9,641 | +4,186 |
| worst c0 peak (image + dynamic) | 59,788 | 56,308 | 55,602 | -4,186 |

This iteration removed a redundant function-type cache search (`fnAlloc` /
`fargsSame`), split the scalar initializer and ternary parsing paths out of
their oversized parents, simplified sign wrapping and address/aggregate
predicates, merged statement counting paths, removed dead arguments from
`pushScope`, and retained only measured text reductions.

## Pass1 parser third optimization pass

After a third pass1-only iteration on branch `smaller`, preserving all 59
compiler sources' `.ast`, `.dat` and `.nam` outputs byte-for-byte:

| Metric | Baseline | Previous pass1 | Current | Change vs baseline |
|--------|---------:|---------------:|--------:|-------------------:|
| c0 static image | 47,875 | 44,107 | 43,785 | -4,090 (-8.5%) |
| c0 text | 44,802 | 41,091 | 40,876 | -3,926 |
| c0 data | 3,073 | 3,016 | 2,909 | -164 |
| worst c0 dynamic (`pass2/lower.c`) | 11,913 | 11,495 | 11,491 | -422 |
| worst c0 stack | 1,077 | 659 | 655 | -422 |
| worst c0 gap | 5,455 | 9,641 | 9,967 | +4,512 |
| worst c0 peak (image + dynamic) | 59,788 | 55,602 | 55,276 | -4,512 |

This iteration extracted the fold arithmetic and struct-member parser stages
from their oversized parents, shared label formatting, simplified static-name
and block-body paths, trimmed lexer buffers, and inlined single-use helpers
only where the linked image shrank.

## Pass2 code generator optimization pass

After a pass2-only size pass on branch `smaller`, keeping every compiler
source's c1 `.s` output, diagnostics, and exit status byte-identical to the
pre-change c1, with the runtime suite (`tests/run ccc`) at 114/114 and the
pass2 self-host parity gate at 10/10 agreeing between Micronix and CP/M 3:

| Metric | Baseline | Current | Change vs baseline |
|--------|---------:|--------:|-------------------:|
| c1 static image | 57,298 | 52,606 | -4,692 (-8.2%) |
| c1 text | 38,782 | 37,107 | -1,675 |
| c1 data | 18,516 | 15,499 | -3,017 |
| worst c1 dynamic (`pass1/fold.c`) | 2,909 | 2,875 | -34 |
| worst c1 stack | 861 | 827 | -34 |
| worst c1 gap | 5,036 | 9,762 | +4,726 |
| worst c1 peak (image + dynamic) | 60,207 | 55,481 | -4,726 |

The pass removed dead lowering helpers and an unreachable long-operation
fallback, packed each rule-table entry from seven bytes to five with
preprocessor-generated compact codes and inverse tables, shared repeated
assembly-output strings across modules, and re-encoded the rule templates and
fragment dictionary with an optimized weighted fragment set (49 fewer data
bytes were recovered again by optimal per-template tokenization). Code-side
cleanup merged duplicate address-conversion and zero-test paths in `tryrule`,
shared the comparison-flag mapping, compacted `baseop`, `reduced`,
`isdestreg`, `sideeffect`, `flipflag`, and comparison predicates, cached
decode fields in the matcher, and folded repeated `label`/`assign` cases.
Diagnostics and stack frames were reduced where measured, and only changes
that reduced the linked target image were retained.

## Peephole optimizer optimization pass

After a peep-only size pass on branch `smaller`, keeping every compiler
source's peephole `.p` output, diagnostics, exit status, and `-v` report
byte-identical to the pre-change peep, with the runtime suite at 114/114,
target peep outputs matching on all 59 sources, the peep self-host source
agreement gate passing, and the CP/M image building:

| Metric | Baseline | Current | Change vs baseline |
|--------|---------:|--------:|-------------------:|
| peep static image | 49,291 | 35,202 | -14,089 (-28.6%) |
| peep text | 34,262 | 30,207 | -4,055 |
| peep data | 15,029 | 4,995 | -10,034 |
| worst peep dynamic (`pass2/lower.c`) | 7,812 | 5,855 | -1,957 |
| worst peep stack | 1,112 | 1,082 | -30 |
| worst peep gap | 8,148 | 24,194 | +16,046 |
| worst peep peak (image + dynamic) | 57,103 | 41,057 | -16,046 |

The pass removed disabled draft rules and their helpers, shrank the literal
pool table from ten bytes an entry to five with the offset reused as the
survivor map and the length removed, moved ids past 256 into on-demand
overflow chunks, shared repeated rule/key strings across modules, and
replaced stdio input/output and formatting with small raw-descriptor I/O and
local formatters (with an empty exit cleanup hook). It also compacted shared
mnemonic predicates, merged small rule helpers, trimmed value-state tables,
and kept only changes that reduced the linked target image.

## Assembler optimization pass

After an asz-only size pass on branch `smaller`, keeping every assembly input's
`.o` bytes, `-l` listing, stdout/stderr diagnostics, exit status, stdin mode and
argument handling byte-identical to the pre-change assembler, with the runtime
suite at 114/114, target Micronix asz outputs matching on all 59 sources, and
the CP/M binary building and agreeing with the host on object and listing
output:

| Metric | Baseline | Current | Change vs baseline |
|--------|---------:|--------:|-------------------:|
| asz static image | 36,380 | 27,117 | -9,263 (-25.5%) |
| asz text | 27,589 | 20,997 | -6,592 |
| asz data | 8,791 | 6,120 | -2,671 |
| CP/M `asz.com` (supplementary) | 38,450 | 34,501 | -3,949 (-10.3%) |
| host `asz` (supplementary) | 80,948 | 78,544 | -2,404 (-3.0%) |

The assembler replaced stdio input/output, listing formatting and temporary
handling with buffered raw-descriptor I/O and compact local number formatters,
with an empty exit cleanup hook, and no longer links the shared `wsobj.o` into
`asz` (the relocation encoder was folded into `asm.c` while leaving `ld` and
`nm` untouched). It also compressed the Z80 instruction and operand tables,
packed mnemonic data, trimmed the jump-relaxation tables and arenas, reused
local-label state across passes, shared repeated formatting/error helpers, and
removed dead reset/clearing code and long-arithmetic library calls where
measured; every measured change that regressed the linked image was reverted.

## Linker optimization pass

After an ld-only size pass on branch `smaller`, keeping all 27 host
linker cases (`.o`/image/relocatable/raw outputs, `-V`/`-v` diagnostics,
stdout/stderr and exit status) byte-identical, with the runtime suite at
114/114, target Micronix ld output matching the pre-change target on
representative link/relocatable/strip/map/A-image cases, and the CP/M binary
building and producing the same object as before:

| Metric | Baseline | Current | Change vs baseline |
|--------|---------:|--------:|-------------------:|
| ld static image | 32,801 | 26,455 | -6,346 (-19.3%) |
| ld text | 26,610 | 22,196 | -4,414 |
| ld data | 6,191 | 4,259 | -1,932 |
| CP/M `ld.com` (supplementary) | 35,726 | 30,113 | -5,613 (-15.7%) |

The linker replaced stdio input/output and formatted output with a small
buffered raw-descriptor file layer and local formatter (with an empty exit
cleanup hook), and no longer links `wsobj.o` (the relocation writer was folded
into `ld.c`, leaving `wsobj.c` for `nm`). It also removed dead non-HiTech
functions and the unused relocation-value helper, merged the common object
parsing/symbol-reading paths between ordinary and archive members, unified
normal and extended symbol relocations, unified the three pass-2 section-copy
paths, removed the per-object bss size scratch array, compacted archive index
reads and several small helpers, replaced repeated usage strings with a table,
and kept only changes that reduced the linked target image.

## Cumulative comparison with baseline

Final static-image, text, and data changes across all measured targets:

| Target | Baseline image | Current image | Image change | Text change | Data change |
|--------|---------------:|--------------:|-------------:|------------:|------------:|
| `pass0` | 49,946 | 43,267 | -6,679 (-13.4%) | -6,848 | +169 |
| `c0` | 47,875 | 43,785 | -4,090 (-8.5%) | -3,926 | -164 |
| `c1` | 57,298 | 52,606 | -4,692 (-8.2%) | -1,675 | -3,017 |
| `peep` | 49,291 | 35,202 | -14,089 (-28.6%) | -4,055 | -10,034 |
| `asz` | 36,380 | 27,117 | -9,263 (-25.5%) | -6,592 | -2,671 |
| `ld` | 32,801 | 26,455 | -6,346 (-19.3%) | -4,414 | -1,932 |
| **Six-image total** | **273,591** | **228,432** | **-45,159 (-16.5%)** | **-27,510** | **-17,649** |

The four compiler passes' worst-case dynamic footprints and peaks:

| Pass | Dynamic baseline | Dynamic current | Dynamic change | Peak baseline | Peak current | Peak change |
|------|-----------------:|----------------:|---------------:|--------------:|-------------:|------------:|
| `pass0` | 11,205 | 10,698 | -507 | 61,151 | 53,965 | -7,186 |
| `c0` | 11,913 | 11,491 | -422 | 59,788 | 55,276 | -4,512 |
| `c1` | 2,909 | 2,875 | -34 | 60,207 | 55,481 | -4,726 |
| `peep` | 7,812 | 5,855 | -1,957 | 57,103 | 41,057 | -16,046 |
| **Total** | **33,839** | **30,919** | **-2,920 (-8.6%)** | **238,249** | **205,779** | **-32,470 (-13.6%)** |

The maximum single-pass peak fell from 61,151 bytes (`pass0` on
`rewrite.c`) to 55,481 bytes (`c1` on `fold.c`), and the tightest remaining
gap rose from 4,042 to 9,762 bytes.

Supplementary tool images:

| Target | Baseline | Current | Change |
|--------|---------:|--------:|-------:|
| CP/M `asz.com` | 38,450 | 34,501 | -3,949 (-10.3%) |
| CP/M `ld.com` | 35,726 | 30,113 | -5,613 (-15.7%) |
| Host `asz` | 80,948 | 78,544 | -2,404 (-3.0%) |

Current CP/M distribution image sizes after the pass are: `cpp.com` 45,809;
`c0.com` 46,105; `c1.com` 55,563; `peep.com` 38,658; `asz.com` 34,501;
`ld.com` 30,113; `ccc.com` 33,827 bytes. The 62K CP/M 3 TPA remains the
validated self-host floor. At the 56K-class CP/M 2.2 TPA (`-t 0xe406`),
`c0` already fails on `pass2/lower.c` and `c1` fails on `pass1/fold.c`;
CP/M 2.2 also lacks the exact last-record byte counts and BDOS 47 chaining
the binary intermediates and driver rely on.
