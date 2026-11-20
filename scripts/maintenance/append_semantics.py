"""Author: Carter Schonwald. Prepare pinned C and run the append observation explorer."""

import argparse
import hashlib
import os
import shutil
import subprocess
import sys
from pathlib import Path

REV = "fa4ad798f6f681031775266044ba1b0cf3c670bd"
ROOT = Path(__file__).resolve().parents[2]
MODEL = ROOT / "models" / "append"
OUT = ROOT / ".generated" / "append"
# Complete function definitions (inclusive, pinned blob line numbers). No
# hand-translated branch fragments. Original positions survive preprocessing.
SLICES = {
    "fs/ext4/inode.c": [(2188, 2193), (2195, 2221), (2423, 2469), (2584, 2679)],
    "fs/ext4/page-io.c": [(170, 207), (583, 634), (636, 702)],
    "fs/xfs/xfs_ioend.c": [(199, 248)],
    "fs/xfs/xfs_ioend.h": [(8, 12)],
    "fs/xfs/xfs_inode.h": [(207, 215)],
    "fs/xfs/xfs_aops.c": [(42, 72)],
    "fs/xfs/xfs_iomap.c": [(620, 750)],
    "fs/btrfs/inode.c": [(3194, 3429)],
    "fs/btrfs/file-item.c": [(46, 67)],
    "lib/errseq.c": [(146, 153), (176, 207)],
    "mm/filemap.c": [(732, 757)],
}
# The parser only needs the typedef namespace. These declarations do not
# establish an ABI; the Haskell projection works on bounded scalar values.
TYPE_NAMES = """loff_t size_t handle_t ext4_io_end_t xfs_off_t xfs_fsize_t
                 xfs_inode_t xfs_mount_t xfs_fileoff_t xfs_filblks_t xfs_trans_t
                 xfs_bmbt_irec_t xfs_ufsize_t uint uint32_t u64 sector_t errseq_t
                 pgoff_t ext4_lblk_t ext4_fsblk_t"""


def prepare(repo: Path, clang: str) -> Path:
    parts = [b"/* grammar-only typedefs */\n"]
    parts.extend(("typedef long " + n + ";\n").encode() for n in TYPE_NAMES.split())
    for path, spans in SLICES.items():
        raw = subprocess.check_output(["git", "-C", str(repo), "show", REV + ":" + path])
        lines = raw.splitlines(keepends=True)
        for first, last in spans:
            if lines[last - 1].strip() != b"}":
                raise ValueError(f"Incomplete definition at {path}:{first}-{last}")
            parts.extend([f'#line {first} "{path}"\n'.encode(), b"".join(lines[first - 1:last])])
    unit = subprocess.run(
        [clang, "--target=x86_64-linux-gnu", "-E", "-x", "c", "-undef", "-nostdinc", "-"],
        input=b"".join(parts), stdout=subprocess.PIPE, check=True,
    ).stdout
    OUT.mkdir(parents=True, exist_ok=True)
    path = OUT / ("slice-" + hashlib.sha3_256(unit).hexdigest()[:12] + ".i")
    if not path.exists() or path.read_bytes() != unit:
        path.write_bytes(unit)
    return path


def check_source(exe: str, unit: Path) -> int:
    """Controls on copies of the parser input. Never edit the Linux checkout."""
    data = unit.read_bytes()
    dest = OUT / "controls"
    dest.mkdir(exist_ok=True)
    cmd = ["why-differ", "ext4-bh", "xfs", "append", "sync", "sync", "remount", "read"]
    for before, after, expected, code in (
        (b"disksize > EXT4_I(inode)->i_disksize", b"disksize < EXT4_I(inode)->i_disksize",
         "iff not data-error [4/8 worlds]", 0),
        (b"err2 = ext4_mark_inode_dirty", b"err2 = unknown_effect",
         "missing boundary for unknown_effect", 1),
    ):
        if data.count(before) != 1:
            raise ValueError("control edit does not identify a unique site: " + repr(before))
        mutated = data.replace(before, after)
        target = dest / ("control-" + hashlib.sha3_256(mutated).hexdigest()[:12] + ".i")
        target.write_bytes(mutated)
        result = subprocess.run([exe, str(target), *cmd], capture_output=True, text=True, check=False)
        if result.returncode != code or expected not in (result.stdout + result.stderr):
            raise RuntimeError(("source sensitivity", result.returncode, result.stdout, result.stderr))
        print("PASS:", expected)
    return 0


def check_join_native(repo: Path, clang: str, exe: str, unit: Path) -> int:
    """Compare the join IR with the original C function, helper calls stubbed."""
    dest = OUT / "join" / "native"
    dest.mkdir(parents=True, exist_ok=True)
    source = subprocess.check_output(["git", "-C", str(repo), "show", REV + ":fs/ext4/inode.c"])
    body = b"".join(source.splitlines(keepends=True)[2583:2679])
    if not body.startswith(b"static int mpage_map_and_submit_extent(") or not body.rstrip().endswith(b"}"):
        raise ValueError("pinned helper not at expected source span")
    (dest / "pinned_join_body.inc").write_bytes(b'#line 2584 "fs/ext4/inode.c"\n' + body)
    cc = os.environ.get("HOST_CLANG", clang)
    if os.name == "nt" and not os.environ.get("HOST_CLANG"):
        libdir = subprocess.check_output(["ghc", "--print-libdir"], text=True).strip()
        bundled = Path(libdir).parent / "mingw/bin/clang.exe"
        if bundled.is_file():
            cc = str(bundled)
    native = dest / ("join-oracle.exe" if os.name == "nt" else "join-oracle")
    subprocess.run([cc, "-std=c11", "-O0", "-Wall", "-Wextra", "-Werror",
                    "-I", str(dest), str(MODEL / "join_oracle.c"), "-o", str(native)], check=True)
    rows = subprocess.check_output([exe, str(unit), "join-oracle-rows"], text=True, timeout=30).splitlines()
    parsed = [r.split() for r in rows]
    if not rows or not all(len(r) == 17 and r[14] in ("return", "again") for r in parsed):
        raise ValueError("invalid differential protocol")
    given = "".join(" ".join(r[:14]) + "\n" for r in parsed)
    expect = [" ".join(r[14:]) for r in parsed]
    got = subprocess.run([str(native)], input=given, text=True, capture_output=True,
                         check=True, timeout=30).stdout.splitlines()
    if len(got) != len(expect):
        raise ValueError(("row count", len(expect), len(got)))
    for row, actual, predicted in zip(rows, got, expect, strict=True):
        if actual != predicted:
            raise ValueError(("native C disagrees", row, actual))
    returns = sum(r.startswith("return ") for r in got)
    print(f"PASS: compiled pinned host C vs extracted fields: {len(rows)} cases "
          f"({returns} returns, {len(rows) - returns} further mapper entries); helper stubs, not Linux execution.")
    return 0


def check_join_source(exe: str, unit: Path) -> int:
    """Mutate one edge / one error-precedence test in ignored copies only."""
    data = unit.read_bytes()
    dest = OUT / "join" / "controls"
    dest.mkdir(parents=True, exist_ok=True)
    query = ["join-run", "map_rc=-11", "progress=1"]
    base = subprocess.check_output([exe, str(unit), *query], text=True)
    if "helper return=-11; recorded inode size=6144" not in base:
        raise ValueError("baseline source control not established")
    for label, old, new, expect in (
        ("precedence", b"if (!err)\n   err = err2;", b"if (err)\n   err = err2;",
         "helper return=0; recorded inode size=6144"),
        ("edge", b"goto invalidate_dirty_pages;\n     goto update_disksize;",
         b"goto invalidate_dirty_pages;\n     return err;", "helper return=-11; recorded inode size=4096"),
    ):
        if data.count(old) != 1:
            raise ValueError(("nonunique mutation site", label))
        path = dest / (label + ".i")
        path.write_bytes(data.replace(old, new))
        got = subprocess.check_output([exe, str(path), *query], text=True)
        if expect not in got:
            raise ValueError(("mutation invisible", label, got))
        if label == "precedence":
            subprocess.run([exe, str(path), "join-proof"], cwd=dest, check=True, capture_output=True)
        print(f"PASS: {label} mutation -> {expect}")
    return 0


def main() -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--kernel", type=Path, default=os.environ.get("LINUX_REPO"))
    p.add_argument("--clang", default=os.environ.get("CLANG") or shutil.which("clang"))
    p.add_argument("--prepare-only", action="store_true")
    p.add_argument("query", nargs=argparse.REMAINDER, help="e.g. why-differ ext4-bh xfs append sync remount read")
    args = p.parse_args()
    last_repo = OUT / "kernel-path.txt"
    repo = Path(args.kernel) if args.kernel else None
    if repo is None and last_repo.is_file():
        repo = Path(last_repo.read_text(encoding="utf-8").strip())
    if repo is None or not repo.is_dir():
        p.error("first run: supply --kernel PATH or set LINUX_REPO (the pinned Git object must exist)")
    clang = args.clang
    if not clang and os.name == "nt":
        candidate = Path(os.environ.get("ProgramFiles", "C:/Program Files")) / "LLVM/bin/clang.exe"
        clang = str(candidate) if candidate.is_file() else None
    if not clang:
        p.error("supply --clang PATH or set CLANG")
    unit = prepare(repo, clang)
    last_repo.write_text(str(repo.resolve()) + "\n", encoding="utf-8")
    if args.prepare_only:
        print(unit)
        return 0
    builddir = "--builddir=" + str(OUT / "cabal")
    subprocess.run(["cabal", "build", builddir, "--jobs=2", "-v0", "exe:append-semantics"], cwd=MODEL, check=True)
    exe = subprocess.check_output(
        ["cabal", "list-bin", builddir, "exe:append-semantics"], cwd=MODEL, text=True,
    ).strip()
    query = args.query[1:] if args.query[:1] == ["--"] else args.query
    if query == ["check-source"]:
        return check_source(exe, unit)
    if query == ["check-join-native"]:
        return check_join_native(repo, clang, exe, unit)
    if query == ["check-join-source"]:
        return check_join_source(exe, unit)
    return subprocess.run([exe, str(unit), *query], cwd=ROOT, check=False).returncode


if __name__ == "__main__":
    sys.exit(main())
