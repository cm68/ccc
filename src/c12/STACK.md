# Stack Frame and Calling Convention

This document describes the stack layout and calling convention pass2 emits.

**IY is the frame pointer.** IX is left free for the code generator to use as a
pointer register variable; both index registers are not saved. The
`fent*`/`fex*` helpers build and unwind the frame.

## Stack Frame Layout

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

**The order is deliberate.** Frame pointer, then the scalar area, then the
callee saves just under it — so the saves stay inside the **7-bit `(iy+d)`
window** — and the bulk last, where big arrays live and are addressed with
16-bit arithmetic anyway. Pass1 computes `savebase`, the scalar area size, and
puts it in the `AST_FUNC` header; pass2 emits it as the word after the prologue
call.

## Prologue

The whole prologue is one call plus a word:

```asm
_foo::
	call	fentb
	.dw	-4          ; -savebase
	ld	hl,-200     ; only if there is more frame below the saves
	add	hl,sp
	ld	sp,hl
```

The helper is chosen by what has to be saved, crossed with what the
first argument is - it arrives in HL (HL':HL when long, see below),
and the `w`/`q` variants spill it into its `(iy+4)` slot as part of
frame setup, so a function with parameters costs the same five bytes
of prologue it always did:

| Saves | no args | byte first arg | word first arg | long first arg |
|-------|---------|----------------|----------------|----------------|
| BC and IX | `fentbx` | `fentbxb` | `fentbxw` | `fentbxq` |
| IX only | `fentx` | `fentxb` | `fentxw` | `fentxq` |
| BC only | `fentb` | `fentbb` | `fentbw` | `fentbq` |
| neither, but a scalar area | `fentn` | `fentnb` | `fentnw` | `fentnq` |
| neither, and no scalar area | `fenter` | `fenterb` | `fenterw` | `fenterq` (no word) |

The `w` family additionally promises that **HL reaches the body
intact and equal to `(iy+4)`**, which is what lets peep's `r_hlarg`
delete a reload of the first parameter.  See HLARG.md for the whole
story.

Even the bare frame-pointer case is **called** rather than written out: the
inline sequence is eight bytes (`push iy` 2, `ld iy,0` 4, `add iy,sp` 2) against
three for a call, and leaving it to the peephole meant paying the eight in every
build that does not run `-O`.

### BC is always saved

`savesbc()` returns 1 unconditionally, and that is not laziness. The
register-variable homes are callee-saved, so a function keeping a variable in BC
must save it — and that used to be the whole test. It is not enough, because the
code generator also uses **BC as scratch** in functions that have no variable
there at all: `ld bc,4` for an offset, `ld c,l / ld b,h` to move a pair. 366 of
the tree's functions do it, and none of them were saving anything.

While callers saved BC around every call, that did not matter. Now that they do
not, it is the difference between a caller's variable surviving a call and not.
The prologue is emitted before the body, so pass2 cannot know whether the
scratch will be used — and since nearly every function uses it, the answer that
costs least to be sure of is *always*.

## Epilogue

Every `return` is a `jp` to the function's own exit label, `X<name>`:

```asm
	jp	Xfoo
Xfoo:
	call	fexb
	.dw	-4          ; offset of the LOWER save from IY
```

| Restores | no args | byte first arg | word first arg | long first arg |
|----------|---------|----------------|----------------|----------------|
| IX and BC | `fexbx` | `fexbxw` | `fexbxw` | `fexbxq` |
| IX only | `fexx` | `fexxw` | `fexxw` | `fexxq` |
| BC only | `fexb` | `fexbw` | `fexbw` | `fexbq` |
| neither | `jp fexit` | `jp fexitw` | `jp fexitw` | `jp fexitq` |

The `fex*` helpers end with the unwind themselves, so there is no `jp fexit`
after them. The `w`/`q` variants discard the spilled first argument on the
way out - it sits above the return address, in stack the caller does not
know exists, so the exit is what drops it, carrying the return address
over the slot through DE. DE is dead at every return - a long comes back
in HL':HL - and none of these touch HL, A, or the shadow set, so a return
value and a condition ride through.

## Argument Passing

A **word** first argument travels in `HL`, a **long** in `HL':HL`, and a
**byte first argument travels in `A`** - it is not promoted to a word. Every
argument after the first is pushed right-to-left before the call. The arg
chain is built last-to-first, so the first argument is evaluated immediately
before the call, exactly where its value is already sitting. A byte after the
first is still a word on the stack, the value in its low byte. A long on the
stack is pushed low word first, so its high word lands at the lower address,
the way a long lies in memory.

The callee's prologue helper spills the first argument back into the
`(iy+4)` slot the caller used to push it into, so the frame is laid out
exactly as the stack convention's was, and `&arg1` arithmetic - walking
included - sees the memory it always saw. A byte argument's `fenterb` entry
moves `A` to `L` first and then runs the word spill; its exit is therefore
the word form (`fexitw`/`fex*`w), which discards the two-byte slot. The
caller drops only what it pushed; the spill is the callee's.

Calls through a pointer with arguments cannot carry the address in HL any
more, so the address is worked out after the pushed arguments and parked
on the stack while the first argument is evaluated, then popped into DE -
dead at every call - and reached through `trampde` (`push de / ret`). A
zero-argument indirect call still goes through `tramp` (`jp (hl)`).

Register-variable parameters are **staged** in the prologue: pass1 assigns them
a register, and pass2 emits the loads from their stack slots right after the
frame is set up. When the staged parameter is the first one, peep's
`r_hlarg` rewrites the load to come from HL (`ld c,l / ld b,h`) or deletes
it outright - the w helpers guarantee HL still holds it. See HLARG.md.

```asm
	ld	c,(iy+4)      ; a byte parameter into C
	ld	c,(iy+6)      ; a word parameter into BC
	ld	b,(iy+7)
	ld	l,(iy+8)      ; a pointer parameter into IX
	ld	h,(iy+9)
	push	hl
	pop	ix
```

### Do not mix conventions

The byte rule is part of the C ABI here, not an optimization a callee may opt
into on its own. A hand-written routine that takes a byte first argument in
`A` declares `SF_ARG8` with `.abi`; a call to function `foo` through
`call po`, `pe` or `p` carries the matching marker, and the linker rejects a
mismatch once the definition is known. A routine built for another byte
convention cannot be linked with these objects.

## Return Values

| Type | Location |
|------|----------|
| byte | `A` |
| word | `HL` |
| long | `HL':HL` (high word in `HL'`, low in `HL`) |

A word or long return is assigned to `HL`/`HL':HL`; a byte return is left in
`A`. The `fex*` helpers preserve `A` through the shadow accumulator, so a
byte return survives the epilogue.

## Local Variable Access

Scalars in the scalar area are reached with `(iy-d)`:

```asm
	ld	a,(iy-1)      ; a byte local
	ld	l,(iy-4)      ; a word local, low byte
	ld	h,(iy-3)      ; high byte
```

Arrays sit below the callee saves and are reached by arithmetic:

```asm
	push	iy
	pop	hl
	ld	de,-200
	add	hl,de         ; -> the array
```

Pass1 assigns the offsets — scalars first so they stay inside the `(iy+d)`
window, arrays after the saves. `assignFrmOff()` gripes with `ER_D_FL` if the
scalar area passes 120 bytes, and pass2 emits a `.error` if the frame grows
large enough to push a callee-save slot past −128.

## Register Variables

| Register | Type | Assigned to |
|----------|------|-------------|
| B | byte | a byte local |
| C | byte | a byte local |
| BC | word | the word local with the highest reference count |
| IX | pointer | the pointer with the most field accesses |

Register variables consume no frame space. Pass1 decides; see
[../pass1/PHASE2.md](../pass1/PHASE2.md) for the policy and the exclusions.

## Stack Cleanup

Pass2 does not emit explicit cleanup after a call. The frame teardown resets SP
from IY, discarding the frame and any accumulated argument pushes at once, so
argument space accumulates during nested calls within a function and is
reclaimed when the function returns.

## Example: Complete Function

```c
short main(int a, char *b)
{
	short c;
	c = a + 42;
	return c;
}
```

`c` is allocated to BC, so there is no scalar area at all.  `a`
arrives in HL; `fentbw` spills it to `(iy+4)` and hands HL through,
and peep has deleted the reload the body used to open with:

```asm
_main::
	call	fentbw
	.dw	0             ; no scalar area
	ld	de,42         ; a is already in HL
	add	hl,de
	ld	c,l           ; -> c, which lives in BC
	ld	b,h
	ld	l,c           ; return c
	ld	h,b
Xmain:
	call	fexbw
	.dw	-2            ; the saved BC, just under an empty scalar area
```
