"""Author: Carter Schonwald. Finite call-boundary graph from imported C execution.
No errseq transition equations are duplicated in this emitter. Every explored
edge is checked against native execution before TLC receives it.
"""
import json
import re
import shutil
import subprocess as sp
from pathlib import Path
from string import Template

ROOT = Path(__file__).resolve().parents[2]
ACTIONS = ["record_eio", "record_enospc", "observe_a", "observe_b", "sample_b"]
INITIAL = (0, 0, 0, 3)
DATA = Template("""------------------------ MODULE ReifiedErrseqData ------------------------
\\* Author: Carter Schonwald. Generated from C -> ANF -> CPS execution.
\\* State tuple: wb_err, cursor_a, cursor_b, flags. Edge: source,target,action,reply.
EXTENDS Integers
DepthBound == $depth
Alphabet == $alphabet
States == $states
Edges == $edges
=============================================================================
""")


def command(args, **kwargs):
    return sp.run(list(map(str,args)), check=True, timeout=60, **kwargs)


def tuple_literal(values):
    return "<<" + ",".join(tuple_literal(v) if isinstance(v,(tuple,list)) else json.dumps(v)
                            for v in values) + ">>"


def signed32(value):
    assert 0 <= value < 2**32
    return value if value < 2**31 else value - 2**32


def parse_row(line):
    pairs = [part.split(":") for part in line.split()]
    assert [int(w) for w,_ in pairs] == [32,32,32,32,64], line
    values = [int(v) for _,v in pairs]
    assert all(0 <= v < 2**int(w) for (w,_),v in zip(pairs,values))
    return values[0], tuple(values[1:])


def explore(query, native, units, depth):
    assert 1 <= depth <= 8, "explicit small exploration bound required"
    states = [INITIAL]
    numbers = {INITIAL:1}
    edges = []
    frontier = [INITIAL]
    expanded = set()
    for _ in range(depth):
        requests = [(state,action) for state in frontier for action in ACTIONS]
        if not requests:
            break
        data = "".join(" ".join([action]+list(map(str,state)))+"\n" for state,action in requests)
        lowered = command([query,"--step","unused",*units],input=data,text=True,capture_output=True).stdout.splitlines()
        host = command([native],input=data,text=True,capture_output=True).stdout.splitlines()
        assert len(lowered) == len(host) == len(requests)
        next_frontier = []
        for request,a,b in zip(requests,lowered,host):
            assert a==b, (request,a,b)
            source,action = request
            reply,target = parse_row(a)
            if target not in numbers:
                states.append(target)
                numbers[target] = len(states)
                next_frontier.append(target)
            edges.append((numbers[source],numbers[target],ACTIONS.index(action)+1,reply))
        expanded.update(frontier)
        frontier = [s for s in next_frontier if s not in expanded]
    assert len(edges) == len(set((src,action) for src,_,action,_ in edges))
    return states,edges


def replay_tlc(log, states, edges):
    frames = re.split(r"(?m)^State \d+:.*\n",log)[1:]
    path = []
    for frame in frames:
        def field(name, pattern):
            match = re.search(r"(?m)^/\\ "+name+r" = "+pattern+r"\s*$",frame)
            assert match, (name,frame[:1000])
            return match.group(1)
        path.append({"node":int(field("node",r"(\d+)")),
                     "depth":int(field("depth",r"(\d+)")),
                     "action":field("action",r'"([^\"]+)"'),
                     "reply":int(field("reply",r"(-?\d+)")) % 2**32})
    assert path and path[0]["node"]==1 and path[0]["depth"]==0
    edge_set = set(edges)
    for previous,current in zip(path,path[1:]):
        assert current["depth"] == previous["depth"]+1
        assert (previous["node"],current["node"],ACTIONS.index(current["action"])+1,current["reply"]) in edge_set
    for item in path:
        item["state"] = states[item["node"]-1]
        item["signed_reply"] = item["reply"] if item["reply"]<2**31 else item["reply"]-2**32
    return path


def check(query, native, units, depth, jar):
    folder = ROOT/".generated/c-reify/tlc"
    folder.mkdir(parents=True,exist_ok=True)
    states,edges = explore(query,native,units,depth)
    graph = {"author":"Carter Schonwald","depth_bound":depth,"actions":ACTIONS,
             "states":states,"edges":edges,
             "boundary":"sequential calls; sample_b includes client cursor initialization"}
    (folder/"graph.json").write_text(json.dumps(graph,indent=2)+"\n")
    # This TLC build has signed-32 integer literals. Use the bijective signed
    # representative of each 32-bit word; graph.json retains original bits.
    # Current projected flags are only 0 or 3, not arbitrary 64-bit values.
    assert all(s[3] in (0,3) for s in states)
    tla_states=[tuple(signed32(v) for v in s[:3])+(s[3],) for s in states]
    tla_edges=[edge[:3]+(signed32(edge[3]),) for edge in edges]
    module = DATA.substitute(depth=depth,alphabet=tuple_literal(ACTIONS),states=tuple_literal(tla_states),
                             edges="{"+",".join(tuple_literal(edge) for edge in tla_edges)+"}")
    (folder/"ReifiedErrseqData.tla").write_text(module)
    for source in (ROOT/"models/reify/targets").iterdir():
        if source.suffix in (".cfg",".tla"):
            shutil.copyfile(source,folder/source.name)
    results = {}
    for cfg,code,invariant in [("TypeOK",0,None),("Repeat",12,"RepeatHypothesis"),
                                ("Cursors",12,"CursorAgreementHypothesis")]:
        args=["java","-Xmx384m","-XX:ActiveProcessorCount=2","-XX:+UseSerialGC","-cp",jar,
              "tlc2.TLC","-workers","1","-seed","17","-fp","0","-metadir","states-"+cfg,
              "-config",cfg+".cfg","ReifiedErrseq.tla"]
        result=sp.run(list(map(str,args)),cwd=folder,text=True,capture_output=True,timeout=60,check=False)
        log=result.stdout+result.stderr
        (folder/(cfg+".log")).write_text(log)
        assert result.returncode==code,(cfg,result.returncode,log[-3000:])
        if invariant:
            assert "Invariant "+invariant+" is violated" in log
            path=replay_tlc(log,states,edges)
            results[cfg]={"exit":code,"counterexample":path}
        else:
            assert "No error has been found" in log
            results[cfg]={"exit":code}
    report={"states":len(states),"native_checked_edges":len(edges),"depth_bound":depth,
            "tlc":results,"boundary":graph["boundary"]}
    (folder/"results.json").write_text(json.dumps(report,indent=2)+"\n")
    return report
