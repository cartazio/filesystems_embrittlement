"""Author: Carter Schonwald. Check errseq operations against the original C."""

import argparse
import subprocess
from pathlib import Path

REVISION = "fa4ad798f6f681031775266044ba1b0cf3c670bd"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("kernel", type=Path)
    args = parser.parse_args()
    project = Path(__file__).resolve().parents[2]
    output = (project / ".generated" / "errseq-translation").resolve()
    output.relative_to(project)
    output.mkdir(parents=True, exist_ok=True)
    source = subprocess.check_output(
        ["git", "-C", str(args.kernel), "show", REVISION + ":lib/errseq.c"])
    # Preserve line numbers and all implementation text; only replace includes.
    extracted = b"".join(b"\n" if line.startswith(b"#include ") else line
                         for line in source.splitlines(keepends=True))
    (output / "errseq_original.inc").write_bytes(
        b'#line 1 "lib/errseq.c"\n' + extracted)
    model = project / "models" / "operational"
    executable = output / "check-errseq.exe"
    subprocess.run(["ghc", "--make", "-Wall", "-Werror", "-O0",
                    "-outputdir", str(output), "-I" + str(output),
                    "CheckErrseq.hs", "Errseq.hs", "errseq_oracle.c",
                    "-o", str(executable)], cwd=model, check=True)
    subprocess.run([str(executable)], check=True)


if __name__ == "__main__":
    main()
