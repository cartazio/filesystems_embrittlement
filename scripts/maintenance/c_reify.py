"""Author: Carter Schonwald. Direct preprocessed C -> local ANF regression runner.
No LLVM reader or optimization pass is used. All generated inputs stay ignored.
"""
import argparse
import json
import os
import random
import subprocess as sp
import sys
from pathlib import Path
from functools import lru_cache
from check_constructor_coverage import verify as constructor_coverage
from prepare_c_frontend import prepare as prepare_frontend, provenance as frontend_provenance

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / ".generated/c-reify"
REV = "fa4ad798f6f681031775266044ba1b0cf3c670bd"


def command(args, **kwargs):
    return sp.run(list(map(str, args)), check=True, timeout=60, **kwargs)


def prepare(repo, cc):
    inc = OUT / "include/linux"
    inc.mkdir(parents=True, exist_ok=True)
    for name in ["err", "bug", "atomic", "errseq", "log2"]:
        (inc / (name + ".h")).write_text("/* projection boundary preincluded */\n")
    result = []
    for name, src, bounds in [("errseq", "lib/errseq.c", None),
                               ("filemap_observer", "mm/filemap.c", (732, 757))]:
        blob = sp.check_output(["git", "-C", str(repo), "show", REV + ":" + src])
        if b"__reify_read_once_errseq" in blob:
            raise ValueError("input collides with reserved READ_ONCE projection symbol")
        first = 1
        if bounds:
            first, last = bounds
            blob = b"".join(blob.splitlines(keepends=True)[first-1:last])
            assert blob.rstrip().endswith(b"}"), "not a complete function"
        c = OUT / (name + ".c")
        c.write_bytes(f'#line {first} "{src}"\n'.encode() + blob)
        i = OUT / (name + ".i")
        command([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc", "-I", inc.parent,
                 "-include", ROOT/"models/reify/c_observer_boundary.h", c, "-o", i])
        result.append(i)
    return result


@lru_cache(maxsize=1)
def frontend_project():
    project = prepare_frontend()
    command(["cabal", "build", "--project-file=" + str(project),
             "--builddir=" + str(ROOT/".generated/append/cabal"), "-j1"],
            cwd=ROOT/"models/append")
    return project


def haskell(name, main):
    exe = OUT / (name + (".exe" if os.name == "nt" else ""))
    command(["cabal", "exec", "--project-file=" + str(frontend_project()),
             "--builddir=" + str(ROOT/".generated/append/cabal"), "--",
             "ghc", "-Wall", "-Werror", "-j1", "-package", "language-c",
             "-i"+str(ROOT/"models/reify"), "-outputdir", OUT/name, "-o", exe,
             ROOT/"scripts/maintenance"/main], cwd=ROOT/"models/append")
    return exe


def verify_scalars(cc):
    import z3
    checker = haskell("scalars", "check_c_scalars.hs")
    paths = {}
    for name in ["scalars", "union_overlap"]:
        paths[name] = OUT/(name+".i")
        command([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc",
                 ROOT/"models/reify/fixtures"/(name+".c"), "-o", paths[name]])
    refusal = command([checker, "--reject-union", paths["union_overlap"]],
                      capture_output=True, text=True).stdout.strip()
    native = OUT/("scalar-oracle.exe" if os.name == "nt" else "scalar-oracle")
    command([cc, "-std=c11", "-Wall", "-Wextra", "-Werror",
             ROOT/"models/reify/scalar_oracle.c", "-o", native])
    cases = []
    for name in ["promote", "unary_promote", "widen_not", "widen_neg", "call_not",
                 "nested_not", "add_not", "compare_not", "assign_not", "init_not",
                 "compound_not"]:
        cases.extend((name, [(8,x)]) for x in range(256))
    for name in ["negative", "widen", "boolcast", "narrow", "store_result", "choose", "straight_line", "merge", "two_calls"]:
        cases.extend((name, [(32,x)]) for x in [0,1,2,127,255,256,65535,0x7fffffff,0x80000000,0xffffffff])
    cases.extend(("sum_chars", [(8,x),(8,y)]) for x in [0,1,127,128,255] for y in [0,1,127,128,255])
    cases.extend((name, []) for name in ["shortc", "volatile_sc", "compound_pointer"])
    cases.extend(("count_loop", [(32,n)]) for n in [0,1,2,7,31])
    cases.extend(("recursive_sum", [(32,n)]) for n in range(11))
    cases.extend((name, [(32,x)]) for name in
                 ["parameter_call","parameter_shadow","parameter_capture"]
                 for x in [0,1,2,255,65535,0x7fffffff,0x80000000,0xffffffff])
    cases.extend(("parameter_diamond", [(32,x),(32,p)])
                 for x in [0,1,255,65535,0xfffffffe,0xffffffff] for p in [0,1])
    cases.extend((name, [(32,n)]) for name in ["parameter_loop","parameter_recursive"]
                 for n in range(11))
    cases.append(("parameter_pointer_entry", []))
    # Defined count range only for native C. Signed right shift follows the
    # selected compiler's arithmetic-shift behavior, not a portable-C claim.
    for name in ["shift_left", "shift_right", "shift_unsigned"]:
        cases.extend((name, [(32,x),(64,y)]) for x in [0,1,255,0x7fffffff,0x80000000,0xffffffff]
                     for y in [0,1,7,16,31])
    native_input = "".join("{} {} {}\n".format(name, args[0][1] if args else 0,
                         args[1][1] if len(args)>1 else 0) for name,args in cases)
    anf_input = "".join(" ".join([name]+[str(v) for pair in args for v in pair])+"\n"
                        for name,args in cases)
    expected = command([native], input=native_input, text=True, capture_output=True).stdout.splitlines()
    actual = command([checker, paths["scalars"]], input=anf_input, text=True, capture_output=True).stdout.splitlines()
    assert len(actual) == len(expected) == len(cases)
    for case, a, b in zip(cases, expected, actual):
        assert a == b, (case, a, b)
    api=haskell("scenario-api","check_c_scenarios.hs")
    api_smt=OUT/"scenario-api.smt2"
    command([api,paths["scalars"],api_smt])
    solver=z3.Solver()
    solver.set(timeout=5000)
    solver.from_file(str(api_smt))
    assert solver.check()==z3.unsat
    return {"native_cases": len(cases), "union_refusal": refusal,
            "scenario_api":"concrete/symbolic separation and validation pass; symbolic result equivalence UNSAT",
            "block_checks": ["straight line: one field", "diamond: four fields, one shared two-caller entry"]}


def verify_scenarios(cc, units, jar):
    import z3
    exe = haskell("query", "query_c.hs")
    folder = OUT/"scenarios"
    folder.mkdir(exist_ok=True)
    command([exe, "--emit", folder, *units], cwd=ROOT)
    native = OUT/("scenario-oracle.exe" if os.name == "nt" else "scenario-oracle")
    command([cc, "-std=c11", "-Wall", "-Wextra", "-Werror", "-I", ROOT/"models/reify",
             "-I", OUT/"include", "-include", ROOT/"models/reify/c_observer_boundary.h",
             OUT/"errseq.c", OUT/"filemap_observer.c", ROOT/"models/reify/scenario_oracle.c",
             ROOT/"models/reify/observer_boundary.c", "-o", native])
    names = ["shared_cursor", "independent_cursors", "sample_before", "sample_after"]
    # Exhaust every valid errno; also exercise ignored zero/positive/out-of-range inputs.
    errors = [(-i) & 0xffffffff for i in range(1,4096)] + [0,1,5,4095,4096,0x80000000,0xfffff000]
    cases = [(name,err) for name in names for err in errors]
    data = "".join("{} {}\n".format(name,err) for name,err in cases)
    expected = command([native], input=data, text=True, capture_output=True).stdout.splitlines()
    actual = command([exe, "--trace", "unused", *units], input=data, text=True, capture_output=True).stdout.splitlines()
    assert len(expected) == len(actual)
    for i,(a,b) in enumerate(zip(expected,actual)):
        assert a==b, (i,a,b)
    scripts = []
    for name in names:
        for path in ["direct", "cps"]:
            source = (folder/(name+"."+path+".smt2")).read_text()
            definitions = "\n".join(line for line in source.splitlines() if line.startswith("(define-fun "))
            for prefix in ["obs_", "query_"]:
                definitions = definitions.replace("(define-fun "+prefix,
                    "(define-fun "+name+"_"+path+"_"+prefix)
            scripts.append(definitions)
    combined = "(set-logic QF_BV)\n(declare-const input_error (_ BitVec 32))\n"+"\n".join(scripts)
    valid = "(and (distinct input_error #x00000000) (bvule (bvneg input_error) #x00000fff))"
    shared = "shared_cursor_cps_obs_second"
    independent = "independent_cursors_cps_obs_second"
    before = "sample_before_cps_obs_second"
    after = "sample_after_cps_obs_second"
    tests = {
        "shared_independent_exact": "(not (= (distinct "+shared+" "+independent+") "+valid+"))",
        "sample_order_exact": "(not (= (distinct "+before+" "+after+") "+valid+"))",
        "shared_second_zero": "(distinct "+shared+" #x00000000)",
        "late_sample_second_zero": "(distinct "+after+" #x00000000)",
    }
    for name in names:
        differences = ["(distinct {0}_direct_{1} {0}_cps_{1})".format(name,label)
                       for label in ["obs_first","obs_second","obs_wb","obs_cursor_a","obs_cursor_b",
                                     "query_first_fails","query_second_fails","query_observations_disagree",
                                     "query_first_eio_second_ok"]]
        tests[name+"_cps_agreement"] = "(or "+" ".join(differences)+")"
        tests[name+"_first_error_exact"] = "(not (= "+name+"_cps_query_first_fails "+valid+"))"
    answers = {}
    for name,query in tests.items():
        script = combined+"\n(assert "+query+")\n(check-sat)\n"
        path = folder/(name+".smt2")
        path.write_text(script)
        solver = z3.Solver()
        solver.set(timeout=5000)
        solver.from_file(str(path))
        result = solver.check()
        assert result == z3.unsat, (name,result)
        answers[name] = str(result)
    witness = "".join("{} 4294967291\n".format(name) for name in names)
    transcript = command([exe, "--trace", "unused", *units], input=witness, text=True, capture_output=True).stdout
    (folder/"eio-witness.txt").write_text(transcript)
    transition_native=OUT/("transition-oracle.exe" if os.name=="nt" else "transition-oracle")
    command([cc, "-std=c11", "-Wall", "-Wextra", "-Werror", "-I", ROOT/"models/reify",
             "-I", OUT/"include", "-include", ROOT/"models/reify/c_observer_boundary.h",
             OUT/"errseq.c", OUT/"filemap_observer.c", ROOT/"models/reify/transition_oracle.c",
             ROOT/"models/reify/observer_boundary.c", "-o", transition_native])
    from export_c_transitions import check
    tlc=check(exe,transition_native,units,4,jar)
    return {"native_protocol_cases":len(cases), "native_trace_rows":len(actual),
            "queries":answers,
            "transition_model":tlc,
            "exact_disagreement_condition":"1 <= unsigned32(-error) <= 4095",
            "boundary":"sequential helper calls; sharing a cursor, not reified open/dup syscalls"}


def verify(cc, units, jar):
    import z3
    exe = haskell("reify", "reify_c.hs")
    command([exe, "--observer-smt", OUT/"Observer.smt2", *units], cwd=ROOT)
    with (OUT/"Observer.anf").open("w", encoding="utf-8") as handle:
        command([exe, "--dump", *units], cwd=ROOT, stdout=handle)
    command([exe, "--cps", "--observer-smt", OUT/"ObserverCPS.smt2", *units], cwd=ROOT)
    with (OUT/"Observer.cps").open("w", encoding="utf-8") as handle:
        command([exe, "--cps", "--dump", *units], cwd=ROOT, stdout=handle)
    checker = haskell("check", "check_c_reification.hs")
    scopes = haskell("scopes", "check_c_scopes.hs")
    fixtures = []
    for name in ["scopes_a", "scopes_b", "data"]:
        dest = OUT/(name+".i")
        command([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc",
                 ROOT/"models/reify/fixtures"/(name+".c"), "-o", dest])
        fixtures.append(dest)
    scope = command([scopes, *fixtures], capture_output=True, text=True).stdout
    (OUT/"scope-check.txt").write_text(scope, encoding="utf-8")
    native = OUT/("oracle.exe" if os.name == "nt" else "oracle")
    command([cc, "-std=c11", "-Wall", "-Wextra", "-Werror", "-I", ROOT/"models/reify",
             "-I", OUT/"include", "-include", ROOT/"models/reify/c_observer_boundary.h",
             OUT/"errseq.c", OUT/"filemap_observer.c", ROOT/"models/reify/observer_oracle.c",
             ROOT/"models/reify/observer_boundary.c",
             "-o", native])
    rng = random.Random(41)
    pairs = [(w, c) for w in (0,5,28,4095,4096,4101,8197,0xffffffff)
             for c in (0,5,4096,4101,8197,0xffffffff)]
    pairs += [(rng.getrandbits(32), rng.getrandbits(32)) for _ in range(1000)]
    pairs += [(w,w) for w in [rng.getrandbits(32) for _ in range(100)]]
    data = "".join(f"{w} {c}\n" for w,c in pairs)
    expected = command([native], input=data, text=True, capture_output=True).stdout.splitlines()
    actual = command([checker, *units], input=data, text=True, capture_output=True).stdout.splitlines()
    assert len(actual) == len(expected) == len(pairs)
    for row, a, b in zip(pairs, expected, actual):
        assert a == b, (row, a, b)
    src = (OUT/"Observer.smt2").read_text()
    cps_src = (OUT/"ObserverCPS.smt2").read_text()
    cps_definitions = "\n".join(line for line in cps_src.splitlines() if line.startswith("(define-fun "))
    cps_definitions = cps_definitions.replace("(define-fun answers ", "(define-fun cps_answers ")
    cps_definitions = cps_definitions.replace("(define-fun pre ", "(define-fun cps_pre ")
    src += "\n" + cps_definitions
    tests = {
        "preimage_equals_forward": ("(not (= pre (= answers #xfffffffb00000000)))", z3.unsat),
        "initial_condition": ("(not (= pre (and (distinct wb cursor) (= (bvand wb #x00000fff) #x00000005))))", z3.unsat),
        "witness": ("(and pre (= wb #x00000005) (= cursor #x00000000))", z3.sat),
        "cps_forward_agreement": ("(distinct answers cps_answers)", z3.unsat),
        "cps_backward_agreement": ("(distinct pre cps_pre)", z3.unsat),
    }
    answers = {}
    for name, (expr, want) in tests.items():
        script = src + "\n(assert " + expr + ")\n(check-sat)\n"
        path = OUT/(name+".smt2")
        path.write_text(script)
        solver = z3.Solver()
        solver.set(timeout=5000)
        solver.from_file(str(path))
        got = solver.check()
        assert got == want, (name, got)
        answers[name] = str(got)
    jump_checks = command([haskell("jump-construction", "check_jump_construction.hs")],
                          capture_output=True, text=True).stdout.strip()
    par_input = OUT / "par-let.i"
    command([cc, "--target=x86_64-linux-gnu", "-E", "-nostdinc",
             ROOT / "models/reify/fixtures/par_let.c", "-o", par_input])
    par_witnesses = command([haskell("par-let", "check_par_let.hs"), par_input],
                            capture_output=True, text=True).stdout.splitlines()
    scalars = verify_scalars(cc)
    scenarios = verify_scenarios(cc, units, jar)
    report = {"author": "Carter Schonwald", "revision": REV, "native_cases": len(pairs),
              "frontend": frontend_provenance(frontend_project()),
              "scalar_regressions": scalars, "jump_construction": jump_checks,
              "constructor_mutation_diagnostics": constructor_coverage(),
              "par_let_direct_and_jump_agreement": par_witnesses, "scenario_checks": scenarios,
              "execution_paths": ["native C", "direct ANF", "jump-only CPS"],
              "native_checks": ["first_return", "retry_return", "wb_err", "cursor", "flags"],
              "scope_checks": scope.splitlines()[:4], "z3_version": z3.get_version_string(),
              "queries": answers,
              "boundary": "projected headers; single observer; sequential cmpxchg; not kernel execution"}
    (OUT/"results.json").write_text(json.dumps(report, indent=2)+"\n")
    print(json.dumps(report, indent=2))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--kernel", type=Path)
    p.add_argument("--clang", type=Path)
    p.add_argument("--prepare-only", action="store_true")
    p.add_argument("--tlc-jar",type=Path,default=Path.home()/"Downloads/tla2tools-1.7.4.jar")
    a = p.parse_args()
    repo = a.kernel or Path((ROOT/".generated/append/kernel-path.txt").read_text().strip())
    lib = Path(sp.check_output(["ghc", "--print-libdir"], text=True).strip())
    cc = a.clang or lib.parent/"mingw/bin/clang.exe"
    OUT.mkdir(parents=True, exist_ok=True)
    units = prepare(repo, cc)
    if a.prepare_only:
        print("\n".join(map(str,units)))
    else:
        verify(cc, units, a.tlc_jar)


if __name__ == "__main__":
    sys.exit(main())
