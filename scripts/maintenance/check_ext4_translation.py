# /// script
# requires-python = ">=3.10"
# dependencies = ["tree-sitter==0.26.0", "tree-sitter-c==0.24.2"]
# ///
"""Author: Carter Schonwald. Compile original C beside operational transcriptions."""

import argparse
import subprocess
from pathlib import Path

import tree_sitter_c
from tree_sitter import Language, Node, Parser

REVISION = "fa4ad798f6f681031775266044ba1b0cf3c670bd"


def function_name(node: Node, source: bytes) -> str | None:
    declarator = node.child_by_field_name("declarator")
    while declarator is not None and declarator.type != "identifier":
        declarator = declarator.child_by_field_name("declarator")
    if declarator is None:
        return None
    return source[declarator.start_byte:declarator.end_byte].decode()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("kernel", type=Path)
    selection = parser.add_mutually_exclusive_group()
    selection.add_argument("--filesystem", choices=["ext4", "xfs", "btrfs"])
    selection.add_argument("--component", choices=["block-flush"])
    args = parser.parse_args()
    target = args.component or args.filesystem or "ext4"
    targets = {
        "ext4": ("fs/ext4/fsync.c", "ext4_sync_file", "CheckExt4.hs", "Ext4Fsync.hs", "ext4_oracle.c"),
        "xfs": ("fs/xfs/xfs_file.c", "xfs_file_fsync", "CheckXfs.hs", "XfsFsync.hs", "xfs_oracle.c"),
        "btrfs": ("fs/btrfs/file.c", "btrfs_sync_file", "CheckBtrfsC.hs", "BtrfsFsync.hs", "btrfs_oracle.c"),
        "block-flush": ("block/blk-flush.c", "blk_insert_flush", "CheckBlockFlushC.hs", "BlockFlush.hs", "block_flush_oracle.c"),
    }
    source_path, function, check_file, model_file, oracle_file = targets[target]
    project = Path(__file__).resolve().parents[2]
    output = (project / ".generated" / (target + "-translation")).resolve()
    output.relative_to(project)
    output.mkdir(parents=True, exist_ok=True)
    source = subprocess.check_output(
        ["git", "-C", str(args.kernel), "show", REVISION + ":" + source_path])
    # STATIC is a kernel macro, not a C storage-class token. Normalize only
    # the parse view with an equal-length replacement; emitted source bytes
    # still come from the unmodified Git blob at the parser's exact offsets.
    parse_source = source.replace(b"\nSTATIC ", b"\nstatic ")
    tree = Parser(Language(tree_sitter_c.language())).parse(parse_source)
    candidates = [n for n in tree.root_node.named_children
                  if n.type == "function_definition"
                  and function_name(n, source) == function]
    if len(candidates) != 1 or candidates[0].has_error:
        raise ValueError(
            "Expected one error-free definition of " + function
            + "; candidate count=" + str(len(candidates))
            + "; error flags=" + str([n.has_error for n in candidates]))
    node = candidates[0]
    prefix = f'#line {node.start_point.row + 1} "{source_path}"\n'.encode()
    (output / (function + ".inc")).write_bytes(
        prefix + source[node.start_byte:node.end_byte] + b"\n")
    model = project / "models" / "operational"
    executable = output / ("check-" + target + ".exe")
    subprocess.run(["ghc", "--make", "-Wall", "-Werror", "-O0",
                    "-outputdir", str(output), "-I" + str(output),
                    check_file, model_file, oracle_file,
                    "-o", str(executable)], cwd=model, check=True)
    subprocess.run([str(executable)], check=True)


if __name__ == "__main__":
    main()
