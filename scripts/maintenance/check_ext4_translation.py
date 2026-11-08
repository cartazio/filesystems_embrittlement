# /// script
# requires-python = ">=3.10"
# dependencies = ["tree-sitter==0.26.0", "tree-sitter-c==0.24.2"]
# ///
"""Author: Carter Schonwald. Compile original C beside its Haskell transcription."""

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
    args = parser.parse_args()
    project = Path(__file__).resolve().parents[2]
    output = (project / ".generated" / "ext4-translation").resolve()
    output.relative_to(project)
    output.mkdir(parents=True, exist_ok=True)
    source = subprocess.check_output(
        ["git", "-C", str(args.kernel), "show", REVISION + ":fs/ext4/fsync.c"])
    tree = Parser(Language(tree_sitter_c.language())).parse(source)
    candidates = [n for n in tree.root_node.named_children
                  if n.type == "function_definition"
                  and function_name(n, source) == "ext4_sync_file"]
    if len(candidates) != 1 or candidates[0].has_error:
        raise ValueError("Expected one error-free ext4_sync_file definition")
    node = candidates[0]
    prefix = f'#line {node.start_point.row + 1} "fs/ext4/fsync.c"\n'.encode()
    (output / "ext4_sync_file.inc").write_bytes(
        prefix + source[node.start_byte:node.end_byte] + b"\n")
    model = project / "models" / "operational"
    executable = output / "check-ext4.exe"
    subprocess.run(["ghc", "--make", "-Wall", "-Werror", "-O0",
                    "-outputdir", str(output), "-I" + str(output),
                    "CheckExt4.hs", "Ext4Fsync.hs", "ext4_oracle.c",
                    "-o", str(executable)], cwd=model, check=True)
    subprocess.run([str(executable)], check=True)


if __name__ == "__main__":
    main()
