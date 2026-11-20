"""Author: Carter Schonwald. Reproduce the pinned two-module compiler input."""
import argparse
import os
import shutil
import subprocess as sp
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / ".generated/llvm-fs"
REV = "fa4ad798f6f681031775266044ba1b0cf3c670bd"


def build(repo, tools):
    OUT.mkdir(parents=True, exist_ok=True)
    inc = OUT / "include/linux"
    inc.mkdir(parents=True, exist_ok=True)
    for name in ["err", "bug", "atomic", "errseq", "log2"]:
        (inc / (name + ".h")).write_text("/* boundary declarations preincluded */\n")
    for name, src, span in [("errseq", "lib/errseq.c", None), ("filemap_observer", "mm/filemap.c", (732,757))]:
        raw = sp.check_output(["git", "-C", str(repo), "show", REV + ":" + src])
        first = 1
        if span:
            first, last = span
            raw = b"".join(raw.splitlines(keepends=True)[first-1:last])
            assert raw.rstrip().endswith(b"}")
        c = OUT / (name + ".c")
        c.write_bytes(f'#line {first} "{src}"\n'.encode() + raw)
        bc = OUT / (name + ".bc")
        sp.run([str(tools/"clang"), "--target=x86_64-linux-gnu", "-O0", "-fno-discard-value-names",
                "-Xclang", "-disable-O0-optnone", "-nostdinc", "-I", str(inc.parent), "-include",
                str(ROOT/"models/reify/errseq_boundary.h"), "-emit-llvm", "-c", str(c), "-o", str(bc)], check=True)
        sp.run([str(tools/"opt"), "-passes=mem2reg,verify", str(bc), "-o", str(OUT/(name+".ssa.bc"))], check=True)


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--kernel", type=Path)
    p.add_argument("--tools", type=Path)
    a = p.parse_args()
    repo = a.kernel or Path((ROOT/".generated/append/kernel-path.txt").read_text().strip())
    tools = a.tools or (Path(sp.check_output(["ghc","--print-libdir"],text=True).strip()).parent/"mingw/bin"
                        if os.name == "nt" else Path(shutil.which("opt")).parent)
    build(repo, tools)
