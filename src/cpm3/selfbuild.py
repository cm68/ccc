#!/usr/bin/env python3
#
# selfbuild.py - compile the CP/M compiler with itself, on CP/M.
#
# The four passes (cpp, c0, c1, peep) and the three tools (asz, ld,
# ccc) are built from the ccc tree's sources by the CP/M .com images
# in destcpm, running under the virtual CP/M in ~/bin/vcpm.  Two
# generations are built: the second must be byte-for-byte the first.
#
# The passes self-hosting is checked by src/cpm3/selfhost.sh; this is
# the stronger check, because it exercises the driver's CCC.SUB
# pipeline, the CP/M peep, and the CP/M assembler and linker on the
# whole compiler.
#
# usage: selfbuild.py [-k]
#	-k	keep the work directory
#
# VCPM= overrides the virtual CP/M binary.
#
import os, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
TREE = os.path.abspath(os.path.join(HERE, "..", ".."))
SRC = os.path.join(TREE, "src")
DESTCPM = os.path.join(TREE, "destcpm")
VCPM = os.environ.get("VCPM", os.path.expanduser("~/bin/vcpm"))

# name, source dir, C sources, asm sources, libraries in link order
COMPS = [
    ("pass0", "cpp",
     ["arena.c", "cfold.c", "cpp.c", "emit.c", "filtutil.c", "flt.c",
      "io.c", "knr.c", "kw.c", "kwtab.c", "lex.c", "lexdata.c", "macro.c",
      "norm.c", "normdecl.c", "normdec2.c", "tdsrc.c", "util.c"],
     ["asmkw.s"], ["LIBCCC.A", "LIBCPM.A"]),
    ("c0", "pass1",
     ["decl.c", "declprs.c", "declare.c", "error.c", "eutil.c", "expr.c",
      "fold.c", "init.c", "istream.c", "lexread.c", "name.c", "outast.c",
      "outfn.c", "outh.c", "parse.c", "pass1.c", "pblock.c", "pfx.c",
      "post.c", "pstmt2.c", "regalloc.c", "skip.c", "swcnt.c", "tparse.c",
      "type.c", "util.c"],
     [], ["LIBCCC.A", "LIBCPMP.A"]),
    ("c1", "pass2",
     ["astio.c", "expr.c", "label.c", "lower.c", "match.c", "parseast.c",
      "pass2.c", "rewrite.c", "rules.c", "ruleidx.c"],
     [], ["LIBCCC.A", "LIBCPMP.A"]),
    ("peep", "peep", ["peep.c", "regs.c", "rules.c", "pool.c", "value.c"], [],
     ["LIBCCC.A", "LIBCPM.A"]),
    ("asz", "tools", ["asm.c", "asmz80.c", "asz.c", "wsobj.c"], [],
     ["LIBCCC.A", "LIBCPM.A"]),
    ("ld", "tools", ["ld.c", "wsobj.c"], [], ["LIBCCC.A", "LIBCPM.A"]),
    ("ccc", "tools", ["ccc.c"], [], ["LIBCCC.A", "LIBCPM.A"]),
]

def make_dist(work):
    """A flat CP/M drive: .COM, .A/.O and .H all in one place."""
    d = os.path.join(work, "dist")
    os.makedirs(d, exist_ok=True)
    for sub in ("bin", "lib"):
        for f in os.listdir(os.path.join(DESTCPM, sub)):
            p = os.path.join(DESTCPM, sub, f)
            if os.path.isfile(p):
                shutil.copy2(p, os.path.join(d, f))
    for f in os.listdir(os.path.join(DESTCPM, "include")):
        p = os.path.join(DESTCPM, "include", f)
        if os.path.isfile(p) and f.endswith(".h"):
            shutil.copy2(p, os.path.join(d, f))
    return d

def log(s):
    print(s, flush=True)
    LOG.write(s + "\n"); LOG.flush()

def run(disk, args, tag):
    e = ENV.copy(); e["CPMDrive_C"] = disk
    log("RUN %s: %s" % (tag, " ".join(args)))
    try:
        p = subprocess.run([VCPM] + args, env=e, cwd="/tmp/opencode",
                           capture_output=True, text=True, timeout=1800)
    except subprocess.TimeoutExpired:
        log("TIMEOUT " + tag); return 1
    out = (p.stdout or "") + (p.stderr or "")
    if p.returncode != 0:
        log("RC %d %s" % (p.returncode, tag)); log(out[-4000:]); return 1
    if "cannot find" in out or "failed" in out or "error" in out.lower():
        log(out[-4000:])
    return 0

def stage(comp, src, dist):
    d = os.path.join(WORK, "build", comp)
    if os.path.exists(d): shutil.rmtree(d)
    os.makedirs(d)
    for f in os.listdir(dist):
        p = os.path.join(dist, f)
        if os.path.isfile(p): shutil.copy2(p, d)
    sd = os.path.join(SRC, src)
    for f in os.listdir(sd):
        if f.endswith((".c", ".h", ".s")):
            shutil.copy2(os.path.join(sd, f), os.path.join(d, f))
    # headers the passes share but do not keep beside themselves
    for sub in ("cpp", "ccclib"):
        hd = os.path.join(SRC, sub)
        for f in os.listdir(hd):
            if f.endswith(".h"):
                dst = os.path.join(d, f)
                if not os.path.exists(dst):
                    shutil.copy2(os.path.join(hd, f), dst)
    return d

def group_sources(names):
    groups, cur, ln = [], [], len("CCC -C -P")
    for n in names:
        if ln + 1 + len(n) > 115 and cur:
            groups.append(cur); cur = []; ln = len("CCC -C -P")
        cur.append(n); ln += 1 + len(n)
    if cur: groups.append(cur)
    return groups

def compile_sources(d, sources):
    for g in group_sources(sources):
        if run(d, ["CCC", "-C", "-P"] + g, "compile " + g[0]) != 0:
            return 1
        for s in g:
            o = os.path.join(d, s[:-2] + ".o")
            if not os.path.exists(o) or os.path.getsize(o) == 0:
                log("missing %s, retrying alone" % o)
                if run(d, ["CCC", "-C", "-P", s], "retry " + s) != 0:
                    return 1
                if not os.path.exists(o) or os.path.getsize(o) == 0:
                    log("STILL missing " + o); return 1
    return 0

def link(d, objs, libs, out):
    for f in os.listdir(d):
        if f.startswith("cccr") and f.endswith(".o"):
            os.unlink(os.path.join(d, f))
    chunks, cur, idx = [], [], 0
    ln = len("LD -r -o CCCR%d.O " % idx)
    cur_bytes = 0
    for o in objs:
        p = os.path.join(d, o)
        sz = os.path.getsize(p) if os.path.exists(p) else 0
        # The command line is not the only limit: a -r link holds the
        # symbols and relocations of every object in the chunk, and
        # c1's lower.o+rules.o together run the 36K linker out of its
        # TPA.  A large object gets a chunk of its own; a chunk stops
        # at 32K of object.
        if cur and (ln + len(o) + 1 > 116 or cur_bytes + sz > 32000
                    or (sz > 20000)):
            chunks.append(cur); idx += 1
            cur = []; ln = len("LD -r -o CCCR%d.O " % idx)
            cur_bytes = 0
        cur.append(o); ln += len(o) + 1; cur_bytes += sz
    if cur: chunks.append(cur)
    for i, c in enumerate(chunks):
        if run(d, ["LD", "-r", "-o", "CCCR%d.O" % i] + c, "chunk %d" % i) != 0:
            return 1
        if not os.path.exists(os.path.join(d, "cccr%d.o" % i)):
            log("missing chunk %d" % i); return 1
    final = ["LD", "-s", "-X", "-o", out, "-Ttext=0x100", "CRTCPM.O"]
    final += ["CCCR%d.O" % i for i in range(len(chunks))]
    final += libs + ["LIBC.A"]
    if len(" ".join(final)) > 120:
        log("final link too long: " + " ".join(final)); return 1
    if run(d, final, "final " + out) != 0:
        return 1
    o = os.path.join(d, out.lower())
    if not os.path.exists(o) or os.path.getsize(o) == 0:
        log("missing output " + o); return 1
    return 0

def build(dist, outdir):
    os.makedirs(outdir, exist_ok=True)
    for comp, src, sources, asms, libs in COMPS:
        log("==== %s (compiler %s) ====" % (comp, dist))
        d = stage(comp, src, dist)
        if compile_sources(d, sources + asms) != 0:
            log("COMPILE FAIL " + comp); return 1
        objs = [s[:-2] + ".o" for s in sources] + [a[:-2] + ".o" for a in asms]
        if link(d, objs, libs, comp.upper() + ".NEW") != 0:
            log("LINK FAIL " + comp); return 1
        shutil.copy2(os.path.join(d, (comp + ".new").lower()),
                     os.path.join(outdir, comp + ".com"))
        log("built " + comp)
    return 0

def cmp_comps(a, b, label):
    rc = 0
    for comp, *_ in COMPS:
        pa = os.path.join(a, comp + ".com"); pb = os.path.join(b, comp + ".com")
        if not os.path.exists(pa) or not os.path.exists(pb):
            log("%s %s missing" % (label, comp)); rc = 1; continue
        da = open(pa, "rb").read(); db = open(pb, "rb").read()
        if da == db:
            log("%s %s: identical (%d)" % (label, comp, len(da)))
        else:
            log("%s %s: DIFFER %d vs %d" % (label, comp, len(da), len(db))); rc = 1
    return rc

def main():
    global WORK, LOG, ENV
    keep = 0
    if len(sys.argv) > 1 and sys.argv[1] == "-k":
        keep = 1
    WORK = os.environ.get("SELFBUILD_WORK") or tempfile.mkdtemp(
        prefix="ccc-selfbuild.")
    os.makedirs(WORK, exist_ok=True)
    LOG = open(os.path.join(WORK, "selfbuild.log"), "w", 1)
    ENV = os.environ.copy()
    ENV.update({"CPMDefault": "c:", "VCPMTPA": "62"})
    log("work: " + WORK)

    dist0 = make_dist(WORK)
    gen1 = os.path.join(WORK, "gen1")
    gen2 = os.path.join(WORK, "gen2")
    for g in (gen1, gen2):
        if os.path.exists(g): shutil.rmtree(g)
    shutil.copytree(dist0, gen1)
    log("=== generation 1 (bootstrap %s) ===" % dist0)
    if build(dist0, gen1) != 0: log("GEN1 FAILED"); return 1
    log("=== compare gen1 vs gen0 ===")
    cmp_comps(gen1, dist0, "gen1/gen0")
    shutil.copytree(gen1, gen2)
    log("=== generation 2 (bootstrap %s) ===" % gen1)
    if build(gen1, gen2) != 0: log("GEN2 FAILED"); return 1
    log("=== compare gen2 vs gen1 ===")
    rc = cmp_comps(gen2, gen1, "gen2/gen1")
    log("SELFBUILD DONE rc=%d" % rc)
    if not keep:
        shutil.rmtree(WORK)
    else:
        log("work kept: " + WORK)
    return rc

if __name__ == "__main__":
    sys.exit(main())
