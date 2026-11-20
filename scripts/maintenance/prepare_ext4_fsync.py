"""Author: Carter Schonwald. Pinned connected ext4/observer/errseq C input.

Copies complete ext4 fsync.c and lib/errseq.c, plus the connected filemap
observer/write-and-wait functions. Projection declarations are explicit.
This prepares input, not an execution or claim of complete filesystem semantics.
"""
import hashlib
import json
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REV = "fa4ad798f6f681031775266044ba1b0cf3c670bd"


def prepare():
    kernel = Path((ROOT / ".generated/append/kernel-path.txt").read_text(encoding="utf8").strip())
    out = ROOT / ".generated/ext4-reify"
    include = out / "include"
    for name in ["linux/time.h", "linux/fs.h", "linux/sched.h", "linux/writeback.h",
                 "linux/blkdev.h", "linux/buffer_head.h", "ext4.h", "ext4_jbd2.h",
                 "trace/events/ext4.h", "linux/err.h", "linux/bug.h", "linux/atomic.h",
                 "linux/errseq.h", "linux/log2.h"]:
        path = include / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("/* projection declarations preincluded */\n", encoding="utf8")
    cc = "C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe"
    header = ROOT / "models/reify/ext4_fsync_boundary.h"
    manifest = dict(author="Carter Schonwald", revision=REV,
                    projection_sha3=hashlib.sha3_256(header.read_bytes()).hexdigest(), inputs=[])
    inputs = []
    for name, source, spans in [("ext4_fsync", "fs/ext4/fsync.c", None),
                               ("errseq", "lib/errseq.c", None),
                               ("filemap_observer", "mm/filemap.c", [(631, 634), (732, 757), (776, 794)])]:
        blob = subprocess.check_output(["git", "-C", str(kernel), "show", REV + ":" + source], timeout=30)
        if b"__reify_read_once_errseq" in blob:
            raise ValueError("input collides with reserved READ_ONCE projection symbol")
        chunks = [(1, blob)] if spans is None else [
            (first, b"".join(blob.splitlines(keepends=True)[first-1:last])) for first, last in spans]
        if spans is not None and any(not part.rstrip().endswith(b"}") for _, part in chunks):
            raise ValueError("filemap extraction does not end at a function boundary")
        path = out / (name + ".c")
        path.write_bytes(b"".join('#line {} "{}"\n'.format(first, source).encode() + part
                                 for first, part in chunks))
        target = path.with_suffix(".i")
        subprocess.run([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc", "-I", str(include),
                        "-include", str(header), str(path), "-o", str(target)], check=True, timeout=30)
        manifest["inputs"].append(dict(source=source, lines=spans,
            source_file_sha3=hashlib.sha3_256(blob).hexdigest(),
            source_sha3=hashlib.sha3_256(b"".join(part for _, part in chunks)).hexdigest(),
            preprocessed_sha3=hashlib.sha3_256(target.read_bytes()).hexdigest()))
        inputs.append(target)
    (out / "input-manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf8")
    return inputs


if __name__ == "__main__":
    print("\n".join(map(str, prepare())))
