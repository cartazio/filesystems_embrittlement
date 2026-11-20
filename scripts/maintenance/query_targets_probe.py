"""Author: Carter Schonwald. Compare query engines on one existing transition export.
No Linux assertions are added here. Run with the workspace's z3 Python environment.
"""
import argparse
import hashlib
import json
import shutil
import subprocess
from pathlib import Path
import z3

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / ".generated/query-targets"


def load_tables(path):
    text = path.read_text(encoding="utf-8")
    def value(name):
        line = next(s for s in text.splitlines() if s.startswith(name + " == "))
        # Generated literal-only tuples, integers and strings. JSON parser,
        # NOT eval or a general TLA parser.
        return json.loads(line.split(" == ", 1)[1].replace("<<", "[").replace(">>", "]"))
    worlds, alphabet = value("Worlds"), value("Alphabet")
    left, right = value("LeftTable"), value("RightTable")
    assert alphabet == ["append", "sync", "remount", "read:4096:4096"]
    assert len(worlds) == len(left) == len(right) == 8
    assert all(row == [[1, "OUTSIDE"]] * 4 for table in (left, right) for row in [table[0][0]])
    for table in (left, right):
        for world in table:
            for row in world:
                assert len(row) == 4
                assert all(isinstance(n, int) and 1 <= n <= len(world) and isinstance(r, str) for n, r in row)
    return worlds, alphabet, left, right


def edges(left, right):
    result = []
    replies = sorted({v for table in (left, right) for w in table for row in w for _, v in row})
    reply_id = {v: i for i, v in enumerate(replies)}
    for w, (lt, rt) in enumerate(zip(left, right, strict=True), 1):
        for l, lr in enumerate(lt, 1):
            for r, rr in enumerate(rt, 1):
                for a, (x, y) in enumerate(zip(lr, rr, strict=True), 1):
                    if x[0] != 1 and y[0] != 1:
                        result.append((w, l, r, a, x[0], y[0], reply_id[x[1]], reply_id[y[1]]))
    return result, replies


def bounded(rows, replies, alphabet):
    s = z3.Solver()
    s.set(timeout=15000)
    w = z3.Int("world")
    ls, rs = [z3.Int("l0")], [z3.Int("r0")]
    s.add(w >= 1, w <= 8, ls[0] == 2, rs[0] == 2)
    actions, la, ra, verdicts = [], [], [], []
    for n in range(1, 7):
        ls.append(z3.Int("l" + str(n))); rs.append(z3.Int("r" + str(n)))
        a, x, y = z3.Ints("a{0} x{0} y{0}".format(n))
        actions.append(a); la.append(x); ra.append(y)
        args = (w, ls[-2], rs[-2], a, ls[-1], rs[-1], x, y)
        s.add(z3.Or([z3.And([v == k for v, k in zip(args, row, strict=True)]) for row in rows]))
        s.push(); s.add(x != y)
        result = s.check(); verdicts.append(str(result))
        (OUT / ("bmc-" + str(n) + ".smt2")).write_text(s.to_smt2(), encoding="utf-8")
        if result == z3.sat:
            m = s.model()
            witness = {
                "world": m[w].as_long(), "length": n,
                "actions": [alphabet[m.eval(v).as_long()-1] for v in actions],
                "left": [replies[m.eval(v).as_long()] for v in la],
                "right": [replies[m.eval(v).as_long()] for v in ra],
            }
            s.pop()
            assert n == 5 and verdicts == ["unsat"] * 4 + ["sat"], verdicts
            return {"bounds": verdicts, "witness": witness}
        assert result == z3.unsat, s.reason_unknown()
        s.pop()
    raise AssertionError("no distinguisher in six actions")


def horn(rows):
    fp = z3.Fixedpoint()
    fp.set(engine="spacer", timeout=15000)
    I, B = z3.IntSort(), z3.BoolSort()
    edge = z3.Function("Edge", I, I, I, I, I, B, B)
    reach = z3.Function("Reach", I, I, I, I, B)
    gap = z3.Function("Gap", I, I, B)
    w, l, r, u, v, n = z3.Ints("w l r u v n")
    g = z3.Bool("g")
    fp.register_relation(edge, reach, gap); fp.declare_var(w, l, r, u, v, n, g)
    for row in sorted(set((w,l,r,u,v,x != y) for w,l,r,_,u,v,x,y in rows)):
        fp.fact(edge(*row))
    for world in range(1,9):
        fp.fact(reach(world, 2, 2, 0))
    fp.rule(reach(w,u,v,n+1), [reach(w,l,r,n), edge(w,l,r,u,v,g)])
    fp.rule(gap(w,n+1), [reach(w,l,r,n), edge(w,l,r,u,v,True)])
    results = {}
    for name, query, expected in [
        ("some_distinction", gap(w,n), z3.sat),
        ("no_failure_distinction", z3.And(gap(w,n), w <= 4), z3.unsat),
        ("under_five", z3.And(gap(w,n), n < 5), z3.unsat),
        ("at_least_100_actions", z3.And(gap(5,n), n >= 100), z3.sat),
    ]:
        ask = z3.Function("Ask_" + name, B)
        fp.register_relation(ask)
        fp.rule(ask(), query)
        target = OUT / ("horn-" + name + ".smt2")
        target.write_text(fp.sexpr() + "\n(query " + str(ask.name()) + ")\n", encoding="utf-8")
        # Test the emitted language, not merely the in-process API terms.
        check = z3.Fixedpoint()
        check.set(engine="spacer", timeout=15000)
        qs = check.parse_file(str(target))
        assert len(qs) == 1
        result = check.query(qs[0])
        if result != expected:
            raise AssertionError((name, result, check.reason_unknown()))
        answer = str(check.get_answer())
        (OUT / ("horn-" + name + ".answer.txt")).write_text(answer + "\n", encoding="utf-8")
        results[name] = str(result)
    return results


def quantifiers(left, right):
    protocol = [1,2,2,3,4]
    rows = []
    for w in range(8):
        answers = []
        for table in (left,right):
            state = 2; replies = []
            for a in protocol:
                state, reply = table[w][state-1][a-1]
                assert state != 1
                replies.append(reply)
            answers.append(replies)
        observed = answers[0][1:3] == ["EIO","OK"] and answers[1][1:3] == ["EIO","OK"]
        rows.append({"world":w+1,"prefix_EIO_OK":observed,"gap":answers[0][-1]!=answers[1][-1],
                     "left":answers[0][-1],"right":answers[1][-1]})
    assert [x["world"] for x in rows if x["prefix_EIO_OK"]] == [5,6,7,8]
    assert all(x["gap"] for x in rows if x["prefix_EIO_OK"])
    # Explicit infinite avoiding behavior in every world: sync forever from
    # the initial state returns OK and remains in the initial state.
    assert all(t[w][1][1] == [2,"OK"] for t in (left,right) for w in range(8))
    return {"fixed_protocol":rows,"inevitable_gap_without_protocol_or_fairness":False,
            "avoidance":"sync forever in state 2 on both sides"}


def tlc(jar, source):
    d = OUT / "tlc"; d.mkdir(exist_ok=True)
    shutil.copyfile(source, d / "ExportedAppend.tla")
    for p in (ROOT / "models/query-targets").iterdir():
        if p.suffix in (".tla",".cfg"): shutil.copyfile(p, d / p.name)
    results = {}
    for cfg, expected in [("SearchPair",12),("Inevitable",13)]:
        command = ["java","-Xmx384m","-XX:ActiveProcessorCount=2","-XX:+UseSerialGC","-cp",str(jar),
                   "tlc2.TLC","-workers","1","-seed","17","-fp","0","-metadir","states-"+cfg,
                   "-config",cfg+".cfg","SearchPair.tla"]
        p = subprocess.run(command,cwd=d,text=True,capture_output=True,timeout=60,check=False)
        log = p.stdout+p.stderr
        (d/(cfg+".log")).write_text(log,encoding="utf-8")
        assert p.returncode == expected,(cfg,p.returncode,log[-2000:])
        results[cfg] = {"exit":p.returncode,"log":str((d/(cfg+".log")).relative_to(ROOT))}
    return results


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("--export",type=Path,default=ROOT/".generated/append/tlc/ExportedAppend.tla")
    p.add_argument("--jar",type=Path,default=Path.home()/"Downloads/tla2tools-1.7.4.jar")
    a=p.parse_args(); OUT.mkdir(parents=True,exist_ok=True)
    worlds,alphabet,left,right=load_tables(a.export)
    rows,replies=edges(left,right)
    report={"author":"Carter Schonwald","z3":z3.get_version_string(),
            "input":str(a.export),"input_sha3_256":hashlib.sha3_256(a.export.read_bytes()).hexdigest(),
            "scope":"Existing bounded append model, not new Linux/IR fidelity evidence.",
            "worlds":worlds,"common_defined_product_edges":len(rows)}
    report["bmc"]=bounded(rows,replies,alphabet)
    report["quantifiers"]=quantifiers(left,right)
    report["horn"]=horn(rows)
    report["tlc"]=tlc(a.jar,a.export)
    (OUT/"results.json").write_text(json.dumps(report,indent=2)+"\n",encoding="utf-8")
    print(json.dumps(report,indent=2))


if __name__=="__main__": main()
