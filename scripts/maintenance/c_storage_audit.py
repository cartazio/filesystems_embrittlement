"""Author: Carter Schonwald. Native/ANF/CPS storage and tag-scope audit.

Exit nonzero on mismatches or import failures; known defects are not passes.
Uses only bounded host processes and ignored scratch, never kernel execution.
"""
import argparse
import json
import os
import subprocess
from pathlib import Path

from c_reify import ROOT, OUT, command, haskell, frontend_project, frontend_provenance


def audit(cc):
    OUT.mkdir(parents=True, exist_ok=True)
    checker = haskell("storage-check", "check_c_storage.hs")
    native = OUT / "storage-oracle.exe"
    command([cc, "-std=c11", "-Wall", "-Wextra", "-Werror",
             ROOT / "models/reify/storage_oracle.c", "-o", native])
    report = {"author": "Carter Schonwald", "cases": [],
              "frontend": frontend_provenance(frontend_project()),
              "scope": "host C vs x86-64 Linux layout-resolved integer storage in both IRs; not kernel execution"}
    origins = OUT / "field-origins.i"
    command([cc, "--target=x86_64-linux-gnu", "-std=c17", "-E", "-nostdinc",
             ROOT / "models/reify/fixtures/field_origins.c", "-o", origins])
    helper = OUT / "record-layout.exe"
    command([cc, "-std=c17", "-Wall", "-Wextra", "-Werror",
             ROOT / "scripts/maintenance/clang_record_layout.c",
             cc.parent.parent / "lib/libclang.dll.a", "-o", helper])
    env = dict(os.environ, PATH=str(cc.parent) + os.pathsep + os.environ["PATH"])
    check_origins = haskell("field-origins", "check_field_origins.hs")
    report["declaration_paths"] = {
        target: command([check_origins, origins, helper, target], env=env,
                        capture_output=True, text=True).stdout.splitlines()
        for target in ["x86_64-linux-gnu", "i386-linux-gnu"]
    }
    for fixture, cases in [
        ("storage_views", [("first_alias", x) for x in [0, 1, 7, 255, 65535]]
         + [("bitfield", x) for x in range(32)]
         + [(name, x) for name in ["crossing", "signed_slice", "packed_direct"]
            for x in [0, 1, 7, 8, 15, 16, 255, 256, 511, 512, 65535]]),
        ("tag_shadow", [("tag_shadow", x) for x in [1, 11, 255, 65535]]),
        ("tag_shadow_same", [("tag_shadow_same", x) for x in [1, 11, 255, 256, 65535]]),
    ]:
        source = OUT / (fixture + ".i")
        command([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc",
                 ROOT / "models/reify/fixtures" / (fixture + ".c"), "-o", source])
        data = "".join("{} {}\n".format(*case) for case in cases)
        expected = command([native], input=data, text=True, capture_output=True).stdout.splitlines()
        observed = subprocess.run([str(checker), str(source), str(helper)], input=data, env=env,
                                  text=True, capture_output=True, timeout=60, check=False)
        rows = observed.stdout.splitlines()
        if observed.returncode == 0 and len(rows) != len(cases):
            raise RuntimeError("checker row count mismatch")
        for index, ((name, x), want) in enumerate(zip(cases, expected, strict=True)):
            row = {"function": name, "input": x, "native": int(want)}
            if observed.returncode:
                row.update(status="import_or_execution_failure", diagnostic=observed.stderr.strip())
            else:
                direct, cps = map(int, rows[index].split())
                row.update(direct=direct, cps=cps,
                           status="pass" if direct == cps == int(want) else "mismatch")
            report["cases"].append(row)
    scope_checker = haskell("tag-scope-check", "check_c_tag_scopes.hs")
    scope_rows = []
    for name, valid in [("forward_shadow", False), ("kind_shadow", True),
                        ("prototype_scope", False), ("recursive_shadow", True)]:
        fixture = ROOT / "models/reify/fixtures" / (name + ".c")
        source = OUT / (name + ".i")
        command([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc", fixture, "-o", source])
        args = [str(cc), "--target=x86_64-linux-gnu", "-std=c11", "-fsyntax-only", str(source)]
        native_check = subprocess.run(args, capture_output=True, text=True, timeout=60, check=False)
        semantic_check = subprocess.run([str(scope_checker), str(source)],
                                        capture_output=True, text=True, timeout=60, check=False)
        native_accepts = native_check.returncode == 0
        imported_accepts = semantic_check.returncode == 0
        scope_rows.append({"fixture": name, "expected_valid": valid,
                           "native_accepts": native_accepts, "imported_accepts": imported_accepts,
                           "native_diagnostic": native_check.stderr.strip(),
                           "imported_diagnostic": semantic_check.stderr.strip(),
                           "status": "pass" if native_accepts == imported_accepts == valid else "mismatch"})
    report["scope_checks"] = scope_rows
    report["scope_failures"] = sum(row["status"] != "pass" for row in scope_rows)
    report["passed"] = sum(row["status"] == "pass" for row in report["cases"])
    report["failed"] = len(report["cases"]) - report["passed"]
    path = OUT / "storage-audit.json"
    path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({key: report[key] for key in ["passed", "failed", "scope_failures", "scope"]}))
    print(path)
    return 1 if report["failed"] or report["scope_failures"] else 0


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--clang", type=Path,
                        default=Path("C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe"))
    raise SystemExit(audit(parser.parse_args().clang))
