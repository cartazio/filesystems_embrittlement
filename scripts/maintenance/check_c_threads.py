"""Author: Carter Schonwald. Source-derived SC graphs and ordering queries.

The order monitor means: no B event may occur until an A event has occurred.
It is a trace restriction, not a claim that a particular barrier enforces it.
Z3 computes finite least fixed points, without a path-length bound.
"""
from collections import defaultdict, deque
import hashlib
import json
import re
from string import Template
from pathlib import Path
import subprocess
import z3
from c_reify import haskell, prepare, frontend_project, frontend_provenance
from c_effect_z3 import checked_query

ROOT=Path(__file__).resolve().parents[2]
OUT=ROOT/".generated/c-threads"

def digest(path):
    return hashlib.sha3_256(path.read_bytes()).hexdigest()

def sources():
    paths=list((ROOT/"models/reify").glob("*.hs"))+list((ROOT/"models/reify").glob("*.h"))
    paths += [Path(__file__),ROOT/"scripts/maintenance/explore_c_threads.hs",
              ROOT/"scripts/maintenance/c_reify.py",ROOT/"scripts/maintenance/c_effect_z3.py",
              ROOT/"models/query-targets/ThreadOrder.tla",ROOT/"models/reify/fixtures/par_let_locks.c",
              ROOT/"models/reify/fixtures/access_modes.c"]
    return {p.relative_to(ROOT).as_posix():digest(p) for p in paths}

def load(folder):
    assert not (folder/"frontier.tsv").read_text(encoding="utf8").strip(), "incomplete graph"
    nodes={}
    for line in (folder/"nodes.tsv").read_text(encoding="utf8").splitlines():
        n,status,bad,returns=line.split("\t",3)
        nodes[int(n)]=dict(status=status,bad=bad=="True",returns=returns)
    events={}
    for line in (folder/"events.tsv").read_text(encoding="utf8").splitlines():
        n,thread,kind,address=line.split("\t",3)
        events[int(n)]=(int(thread),kind,json.loads(address))
    edges=[]
    for line in (folder/"edges.tsv").read_text(encoding="utf8").splitlines():
        i,a,b,detail=line.split("\t",3)
        edges.append(dict(id=int(i),source=int(a),target=int(b),event=events[int(i)],detail=detail))
    assert len(events)==len(edges)
    assert all(e["source"] in nodes and e["target"] in nodes for e in edges)
    # In this concrete workload no heap bitvector may have unknown knownness.
    assert "Nothing" not in (folder/"states.txt").read_text(encoding="utf8")
    return nodes,edges

def tlc(target,nodes,edges,flags,want_bad):
    module=ROOT/"models/query-targets/ThreadOrder.tla"
    (target/module.name).write_bytes(module.read_bytes())
    def aset(values):
        return "{"+",".join(map(str,values))+"}"
    pairs="<<"+",".join("<<"+str(e["source"])+","+str(e["target"])+">>" for e in edges)+">>"
    data=Template("""---------------- MODULE ThreadOrderRun ----------------
EXTENDS ThreadOrder
ModelNodes == $nodes
ModelEdges == $edges
ModelA == $a
ModelB == $b
ModelBad == $bad
=======================================================
""").substitute(nodes=aset(sorted(nodes)),edges=pairs,
        a=aset(i+1 for i,e in enumerate(edges) if flags[e["id"]][0]),
        b=aset(i+1 for i,e in enumerate(edges) if flags[e["id"]][1]),
        bad=aset(n for n,node in nodes.items() if node["bad"]))
    (target/"ThreadOrderRun.tla").write_text(data,encoding="utf8")
    cfg="INIT Init\nNEXT Next\nINVARIANTS TypeOK NoDuplicate\nCHECK_DEADLOCK FALSE\nCONSTANTS\n" + "\n".join(
        name+" <- Model"+name for name in ["Nodes","Edges","A","B","Bad"])+"\n"
    (target/"ThreadOrder.cfg").write_text(cfg,encoding="utf8")
    jar=Path.home()/"Downloads/tla2tools-1.7.4.jar"
    result=subprocess.run(["java","-Xmx384m","-XX:ActiveProcessorCount=2","-XX:+UseSerialGC",
        "-cp",str(jar),"tlc2.TLC","-workers","1","-seed","17","-fp","0",
        "-metadir","tlc-states","-config","ThreadOrder.cfg","ThreadOrderRun.tla"],
        cwd=target,capture_output=True,text=True,timeout=60)
    log=result.stdout+result.stderr
    (target/"tlc.log").write_text(log,encoding="utf8")
    assert result.returncode==(12 if want_bad else 0),log[-3000:]
    witness=[]
    if want_bad:
        assert "Invariant NoDuplicate is violated" in log
        trace=[]
        for chunk in re.split(r"State \d+:",log)[1:]:
            n=re.search(r"/\\ node = (\d+)",chunk)
            s=re.search(r"/\\ seen = (TRUE|FALSE)",chunk)
            if n and s: trace.append((int(n[1]),s[1]=="TRUE"))
        assert trace and trace[0]==(0,False) and nodes[trace[-1][0]]["bad"],trace
        for (u,seen),(v,next_seen) in zip(trace,trace[1:]):
            candidates=[e for e in edges if e["source"]==u and e["target"]==v
                and (not flags[e["id"]][1] or seen) and next_seen==(seen or flags[e["id"]][0])]
            assert candidates,(u,v,seen,next_seen)
            witness.append(candidates[0]["id"])
    else:
        assert "No error has been found" in log
    return dict(exit=result.returncode,graph_replayed_edges=witness,jar_sha3=digest(jar))

def query(folder,nodes,edges,label,order=None):
    target=folder/label; target.mkdir(exist_ok=True)
    width=max(1,max(nodes).bit_length()); sort=z3.BitVecSort(width); boolean=z3.BoolSort()
    fp=z3.Fixedpoint(); fp.set(engine="datalog",timeout=15000)
    edge=z3.Function("Edge",sort,sort,boolean,boolean,boolean)
    bad=z3.Function("Bad",sort,boolean); final=z3.Function("Final",sort,boolean)
    run=z3.Function("Run",sort,boolean,boolean)
    before=z3.Function("BeforeBad",sort,boolean,boolean)
    failure=z3.Function("Failure",boolean); completion=z3.Function("Completion",boolean)
    fp.register_relation(edge,bad,final,run,before,failure,completion)
    u,v=z3.Consts("u v",sort); seen,a,b=z3.Bools("seen a b")
    fp.declare_var(u,v,seen,a,b)
    flags={e["id"]: (order is not None and e["event"]==order[0],
                      order is not None and e["event"]==order[1]) for e in edges}
    if order:
        assert any(a for a,_ in flags.values()) and any(b for _,b in flags.values()), "order names absent event"
    for e in edges:
        fp.fact(edge(e["source"],e["target"],*flags[e["id"]]))
    for n,node in nodes.items():
        if node["bad"]: fp.fact(bad(n))
        if node["status"]=="finished": fp.fact(final(n))
    fp.fact(run(0,False))
    permitted=z3.Or(z3.Not(b),seen)
    fp.rule(run(v,z3.Or(seen,a)),[run(u,seen),edge(u,v,a,b),permitted])
    fp.rule(before(u,seen),bad(u))
    fp.rule(before(u,seen),[edge(u,v,a,b),permitted,before(v,z3.Or(seen,a))])
    fp.rule(failure(),[run(u,seen),bad(u)])
    fp.rule(completion(),[run(u,seen),final(u)])
    # Independent worklist reference for relation equality and concrete witnesses.
    outgoing=defaultdict(list)
    for e in edges: outgoing[e["source"]].append(e)
    reached={(0,False)}; parents={}; queue=deque(reached)
    while queue:
        state=queue.popleft(); n,was_seen=state
        for e in outgoing[n]:
            is_a,is_b=flags[e["id"]]
            if is_b and not was_seen: continue
            nxt=(e["target"],was_seen or is_a)
            if nxt not in reached:
                reached.add(nxt); parents[nxt]=(state,e); queue.append(nxt)
    backwards={(n,s) for n,node in nodes.items() if node["bad"] for s in [False,True]}
    changed=True
    while changed:
        old=len(backwards)
        for e in edges:
            is_a,is_b=flags[e["id"]]
            for s in [False,True]:
                if (not is_b or s) and (e["target"],s or is_a) in backwards:
                    backwards.add((e["source"],s))
        changed=len(backwards)!=old
    bad_states=sorted(s for s in reached if nodes[s[0]]["bad"])
    completed=any(nodes[n]["status"]=="finished" for n,_ in reached)
    results={name:checked_query(fp,relation,target,name,expected) for name,relation,expected in [
        ("reachable",run,reached),("backwards",before,backwards),
        ("duplicate_error",failure,bool(bad_states)),("completion",completion,completed)]}
    witness=[]
    if bad_states:
        state=bad_states[0]
        while state in parents:
            state,e=parents[state]; witness.append(e)
        witness.reverse()
        assert state==(0,False)
    tlc_result=tlc(target,nodes,edges,flags,bool(bad_states))
    report=dict(order=order,queries=results,witness=witness,tlc=tlc_result)
    (target/"results.json").write_text(json.dumps(report,indent=2)+"\n",encoding="utf8")
    return dict(duplicate=results["duplicate_error"]["result"],completion=results["completion"]["result"],
                reachable=len(reached),predecessors=len(backwards),witness_steps=len(witness),tlc=tlc_result["exit"])

def main():
    snapshot=sources()
    kernel=Path((ROOT/".generated/append/kernel-path.txt").read_text(encoding="utf8").strip())
    clang=Path("C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe")
    units=prepare(kernel,clang)
    inputs={p.relative_to(ROOT).as_posix():digest(p) for p in units}
    exe=haskell("threads","explore_c_threads.hs")
    fixture=ROOT/"models/reify/fixtures/par_let_locks.c"
    lock_input=units[0].parent/"par-let-locks.i"
    subprocess.run([clang,"--target=x86_64-linux-gnu","-std=c17","-E","-nostdinc",
                    fixture,"-o",lock_input],check=True,timeout=60)
    inputs[lock_input.relative_to(ROOT).as_posix()]=digest(lock_input)
    locks=subprocess.run([exe,"--operand-locks",lock_input],check=True,timeout=60,
                         capture_output=True,text=True).stdout.strip()
    access_input=units[0].parent/"access-modes.i"
    subprocess.run([clang,"--target=x86_64-linux-gnu","-std=c17","-E","-nostdinc",
                    ROOT/"models/reify/fixtures/access_modes.c","-o",access_input],check=True,timeout=60)
    inputs[access_input.relative_to(ROOT).as_posix()]=digest(access_input)
    modes=subprocess.run([exe,"--access-modes",access_input],check=True,timeout=60,
                         capture_output=True,text=True).stdout.splitlines()
    subprocess.run([str(exe),str(OUT),*map(str,units)],check=True,timeout=120,cwd=ROOT)
    report=dict(author="Carter Schonwald",interpretation="SC whole-cell reads/writes; atomic cmpxchg/clear_bit; owner locks; fixed threads; no fairness or LKMM claim",
                sources=snapshot,inputs=inputs,operand_lock_observations=locks,atomic_counter_observations=modes,frontend=frontend_provenance(frontend_project()),views={})
    for view in ["unprotected","file-locked"]:
        folder=OUT/view; nodes,edges=load(folder)
        assert not any(n["status"]=="deadlock" for n in nodes.values())
        queries={"unrestricted":query(folder,nodes,edges,"unrestricted")}
        if view=="unprotected":
            queries["cursor_write_before_other_cursor_read"]=query(folder,nodes,edges,"cursor-order",
                ((0,"write","file.f_wb_err"),(1,"read","file.f_wb_err")))
            queries["cursor_write_before_other_error_read"]=query(folder,nodes,edges,"error-order",
                ((0,"write","file.f_wb_err"),(1,"read-once","mapping.wb_err")))
        report["views"][view]=dict(nodes=len(nodes),edges=len(edges),frontier=0,queries=queries)
    assert report["views"]["unprotected"]["queries"]["unrestricted"]["duplicate"]=="sat"
    assert report["views"]["file-locked"]["queries"]["unrestricted"]["duplicate"]=="unsat"
    assert sources()==snapshot and all(digest(ROOT/p)==h for p,h in inputs.items()), "inputs changed during run"
    report["payloads"]={p.relative_to(OUT).as_posix():digest(p) for view in report["views"]
        for p in (OUT/view).rglob("*") if p.is_file() and "tlc-states" not in p.parts}
    draft=OUT/"results.json---draft-v2"
    draft.write_text(json.dumps(report,indent=2)+"\n",encoding="utf8")
    draft.replace(OUT/"results.json")
    print(json.dumps(report["views"],indent=2))

if __name__=="__main__":
    main()
