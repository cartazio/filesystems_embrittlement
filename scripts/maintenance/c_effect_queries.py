"""Author: Carter Schonwald. Query domain-selected imported-C control graphs.

These are data-forgetting and selected-boolean-region abstractions, not a
complete feasible execution model.
TLC sees the entire reached fixed-point graph, with explicit selected effects.
Backward reachability retains branch and abstract-call annotations for refinement.
"""
import hashlib
import json
import re
import shutil
import subprocess
from collections import defaultdict, deque
from pathlib import Path
from string import Template

from c_reify import haskell, frontend_project, frontend_provenance
from prepare_ext4_fsync import prepare
from prepare_c_frontend import contents as frontend_contents, PATCH_SOURCES

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / ".generated/ext4-reify/effects"
SELECTED = {"flushes": "flush", "atomics": "cmpxchg",
            "boolean-flushes": "flush", "boolean-atomics": "cmpxchg", "outcomes": "flush"}
ALPHABET = {"flush", "observer", "cmpxchg", "assertion"}
GRAPH_FILES = ("nodes.tsv", "edges.tsv", "events.tsv", "frontier.tsv", "returns.tsv")


def digest(path):
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def generation_sources():
    # Conservative local module set: presentation changes also stale the saved
    # program.cps. This is not a general build-dependency discovery mechanism.
    paths = set((ROOT / "models/reify").glob("*.hs"))
    paths.update(ROOT / "scripts/maintenance" / name for name in
                 (*PATCH_SOURCES, "c_reify.py", "prepare_ext4_fsync.py",
                  "explore_c_effects.hs", "c_effect_queries.py"))
    paths.update(ROOT / name for name in
                 ("models/reify/ext4_fsync_boundary.h",
                  "models/reify/targets/ControlEffects.tla",
                  "models/reify/targets/EffectsSafety.cfg"))
    return {p.relative_to(ROOT).as_posix(): digest(p) for p in sorted(paths)}


def validate_generation(folder=OUT, record=None):
    """Validate saved-generation bytes AND current local source freshness.

    Deliberately does not call prepare(): checking evidence must not regenerate
    its inputs. Old manifests without payload bindings require a fresh run.
    """
    if record is None:
        record = json.loads((folder / "results.json").read_text(encoding="utf8"))
    if not all(key in record for key in ("payloads", "prepared_inputs")):
        raise ValueError("unbound historical graph: rerun c_effect_queries.py")
    if record["sources"] != generation_sources():
        raise ValueError("generation source changed: rerun c_effect_queries.py")
    required = {"program.cps"} | {view + "/" + name for view in SELECTED for name in GRAPH_FILES}
    if not required <= record["payloads"].keys():
        raise ValueError("incomplete graph payload binding")
    prepared_names = {".generated/ext4-reify/" + name for name in
                      ("ext4_fsync.i", "errseq.i", "filemap_observer.i", "input-manifest.json")}
    if record["prepared_inputs"].keys() != prepared_names:
        raise ValueError("incomplete prepared input binding")
    for base, entries in ((ROOT, record["prepared_inputs"]), (folder, record["payloads"])):
        for name, expected in entries.items():
            if digest(base / name) != expected:
                raise ValueError("generation payload/input changed: " + str(base / name))
    saved = record["frontend"]
    base = ROOT / ".generated/c-frontend" / saved["source_key"]
    if frontend_provenance(base / "cabal.project") != saved:
        raise ValueError("frontend manifest changed")
    manifest = json.loads((base / "source-manifest.json").read_text(encoding="utf8"))
    if manifest["files"] != frontend_contents(base / "language-c"):
        raise ValueError("frontend source tree changed")
    if digest(base / "lexical.patch") != saved["patch_sha3"]:
        raise ValueError("frontend patch changed")
    if manifest["inputs"] != {name: digest(ROOT / "scripts/maintenance" / name) for name in PATCH_SOURCES}:
        raise ValueError("frontend patch inputs changed")
    return record


DATA = Template(r"""------------------------ MODULE ControlEffectsData ------------------------
\* Author: Carter Schonwald. Generated, domain-selected control interpretation.
EXTENDS Integers, FiniteSets
States == $states
Alphabet == $alphabet
Edges == $edges
=============================================================================
""")
NEGATIVE = Template('INIT Init\nNEXT Next\nCONSTANT Selected = "$selected"\n'
                    'INVARIANT NoSelected\nCHECK_DEADLOCK FALSE\n')


def tla(value):
    if isinstance(value, (tuple, list)):
        return "<<" + ",".join(map(tla, value)) + ">>"
    if isinstance(value, set):
        return "{" + ",".join(tla(x) for x in sorted(value)) + "}"
    return json.dumps(value)


def load(folder):
    nodes = {}
    for line in (folder / "nodes.tsv").read_text(encoding="utf8").splitlines():
        number, status, point = line.split("\t", 2)
        nodes[int(number)] = dict(status=status, point=point)
    edges = []
    for line in (folder / "edges.tsv").read_text(encoding="utf8").splitlines():
        number, source, target, _ = line.split("\t", 3)
        edges.append(dict(id=int(number), source=int(source), target=int(target), events=[]))
    by_id = {e["id"]: e for e in edges}
    for line in (folder / "events.tsv").read_text(encoding="utf8").splitlines():
        number, kind, detail = line.split("\t", 2)
        by_id[int(number)]["events"].append(dict(kind=kind, detail=detail))
    frontier = list(map(int, (folder / "frontier.tsv").read_text(encoding="utf8").splitlines()))
    assert set(nodes) == set(range(1, len(nodes) + 1))
    assert set(by_id) == set(range(1, len(edges) + 1))
    assert all(e["source"] in nodes and e["target"] in nodes for e in edges)
    return nodes, edges, frontier


def preimage_and_witness(nodes, edges, selected):
    outgoing, incoming = defaultdict(list), defaultdict(list)
    for e in edges:
        outgoing[e["source"]].append(e)
        incoming[e["target"]].append(e)
    goals = [e for e in edges if any(x["kind"] == selected for x in e["events"])]
    before = {e["source"] for e in goals}
    queue = deque(sorted(before))
    while queue:
        for e in incoming[queue.popleft()]:
            if e["source"] not in before:
                before.add(e["source"])
                queue.append(e["source"])
    parents = {1: None}
    queue = deque([1])
    found = None
    while queue and found is None:
        source = queue.popleft()
        for e in outgoing[source]:
            if any(x["kind"] == selected for x in e["events"]):
                found = e
                break
            if e["target"] not in parents:
                parents[e["target"]] = e
                queue.append(e["target"])
    witness = []
    if found is not None:
        witness.append(found)
        while parents[witness[-1]["source"]] is not None:
            witness.append(parents[witness[-1]["source"]])
        witness.reverse()
    assert (1 in before) == bool(witness)
    assert all(e["source"] in before for e in witness)
    return dict(target_effect=selected, predecessor_nodes=sorted(before),
                points={str(n): nodes[n] for n in sorted(before)}, witness=witness)


def replay(log, edges):
    by_id = {e["id"]: e for e in edges}
    frames = re.split(r"(?m)^State \d+:.*\n", log)[1:]
    path = []
    for frame in frames:
        node = re.search(r"(?m)^/\\ node = (\d+)\s*$", frame)
        edge = re.search(r"(?m)^/\\ edge = (\d+)\s*$", frame)
        assert node and edge, frame[:500]
        path.append((int(node[1]), int(edge[1])))
    assert path and path[0] == (1, 0)
    result = []
    for (source, _), (target, number) in zip(path, path[1:]):
        e = by_id[number]
        assert (e["source"], e["target"]) == (source, target)
        result.append(e)
    return result


def check(folder, selected, jar):
    nodes, edges, frontier = load(folder)
    assert not frontier, "unexpanded frontier: cannot claim fixed-point safety"
    rows = [(e["id"], e["source"], e["target"],
             {x["kind"] for x in e["events"]} & ALPHABET) for e in edges]
    # Each selected invocation is a separate machine step. Reject an exporter
    # that collapses flush/observer order into one unordered edge event set.
    assert all(not {"flush", "observer"} <= row[3] for row in rows)
    data = DATA.substitute(states=tla([nodes[n]["status"] for n in sorted(nodes)]),
                           alphabet=tla(ALPHABET), edges="{" + ",".join(map(tla, rows)) + "}")
    (folder / "ControlEffectsData.tla").write_text(data, encoding="utf8")
    for name in ["ControlEffects.tla", "EffectsSafety.cfg"]:
        shutil.copyfile(ROOT / "models/reify/targets" / name, folder / name)
    (folder / "Selected.cfg").write_text(NEGATIVE.substitute(selected=selected), encoding="utf8")
    queries = preimage_and_witness(nodes, edges, selected)
    results = {}
    for config, expected in [("EffectsSafety", 0), ("Selected", 12)]:
        command = ["java", "-Xmx384m", "-XX:ActiveProcessorCount=2", "-XX:+UseSerialGC",
                   "-cp", str(jar), "tlc2.TLC", "-workers", "1", "-seed", "17", "-fp", "0",
                   "-metadir", "states-" + config, "-config", config + ".cfg", "ControlEffects.tla"]
        result = subprocess.run(command, cwd=folder, text=True, capture_output=True, timeout=90, check=False)
        log = result.stdout + result.stderr
        (folder / (config + ".log")).write_text(log, encoding="utf8")
        assert result.returncode == expected, (config, result.returncode, log[-3000:])
        if expected == 0:
            assert "No error has been found" in log
            results[config] = dict(exit=0)
        else:
            assert "Invariant NoSelected is violated" in log
            witness = replay(log, edges)
            assert any(x["kind"] == selected for e in witness for x in e["events"])
            results[config] = dict(exit=expected, witness=witness)
    queries["tlc"] = results
    (folder / "queries.json").write_text(json.dumps(queries, indent=2) + "\n", encoding="utf8")
    return dict(nodes=len(nodes), edges=len(edges), frontier=len(frontier),
                effect=selected, predecessor_nodes=len(queries["predecessor_nodes"]),
                witness_steps=len(queries["witness"]), tlc={k:v["exit"] for k,v in results.items()})


def refinement(coarse_folder, refined_folder, selected):
    coarse_nodes, coarse_edges, cf = load(coarse_folder)
    refined_nodes, refined_edges, rf = load(refined_folder)
    assert not cf and not rf
    projection = dict(tuple(map(int, line.split("\t"))) for line in
                      (refined_folder / "erasure.tsv").read_text(encoding="utf8").splitlines())
    assert set(projection) == set(refined_nodes) and projection[1] == 1
    assert set(projection.values()) <= set(coarse_nodes)

    def annotations(edge):
        return tuple((e["kind"], e["detail"]) for e in edge["events"]
                     if e["kind"] not in {"guard-value", "opaque-zero", "opaque-nonzero"})

    old_edges = {(e["source"], e["target"], annotations(e)) for e in coarse_edges}
    for e in refined_edges:
        assert (projection[e["source"]], projection[e["target"]], annotations(e)) in old_edges, e
    for node, old in projection.items():
        assert refined_nodes[node] == coarse_nodes[old], (node, old)

    old_query = preimage_and_witness(coarse_nodes, coarse_edges, selected)
    outgoing = defaultdict(list)
    for e in refined_edges:
        outgoing[e["source"]].append(e)
    # Lift the previous shortest abstract witness, keeping all matching refined
    # configurations. A failed lift identifies where that path loses support.
    states = {1}
    rejected = None
    for index, e in enumerate(old_query["witness"]):
        available = [step for node in sorted(states) for step in outgoing[node]]
        next_states = {step["target"] for step in available
                       if projection[step["target"]] == e["target"] and annotations(step) == annotations(e)}
        if not next_states:
            rejected = dict(step=index + 1, coarse_edge=e, refined_states=sorted(states),
                            available_edges=available)
            break
        states = next_states
    result = dict(all_refined_edges_simulated=True, checked_edges=len(refined_edges),
                  coarse_witness_steps=len(old_query["witness"]), rejected=rejected,
                  surviving_lifts=sorted(states) if rejected is None else [])
    (refined_folder / "refinement.json").write_text(json.dumps(result, indent=2) + "\n", encoding="utf8")
    return dict(checked_edges=len(refined_edges), old_witness_rejected_at=None if rejected is None else rejected["step"])


def main():
    sources = generation_sources()
    units = prepare()
    prepared = {p.relative_to(ROOT).as_posix(): digest(p)
                for p in [*units, OUT.parent / "input-manifest.json"]}
    exe = haskell("effects", "explore_c_effects.hs")
    subprocess.run([str(exe), str(OUT), "20000", *map(str, units)], cwd=ROOT, check=True, timeout=90)
    jar = Path.home() / "Downloads/tla2tools-1.7.4.jar"
    result = dict(author="Carter Schonwald", frontend=frontend_provenance(frontend_project()),
                  input_manifest=json.loads((OUT.parent / "input-manifest.json").read_text(encoding="utf8")),
                  tlc_jar_sha3=hashlib.sha3_256(jar.read_bytes()).hexdigest(),
                  domains={"coarse": "all data forgotten; both branch arms",
                           "refined": "exact constants and automatic boolean regions; weak updates for repeated sites; opaque calls havoc escaped cells",
                           "outcomes": "boolean regions plus opaque integral zero/nonzero results with call-site provenance; not exact errno"},
                  opaque_results="precision-dependent unknown or zero/nonzero; terminal assertion; sequential environment effects at opaque boundaries",
                  sources=sources, prepared_inputs=prepared,
                  scope="selected explicit sites in imported source; no kernel/concurrency/feasibility claim",
                  views={name: check(OUT / name, selected, jar) for name, selected in SELECTED.items()},
                  refinement={name: refinement(OUT / coarse, OUT / refined, selected)
                              for name, coarse, refined, selected in
                              [("flushes", "flushes", "boolean-flushes", "flush"),
                               ("atomics", "atomics", "boolean-atomics", "cmpxchg"),
                               ("outcomes", "flushes", "outcomes", "flush")]})
    payloads = [OUT / "program.cps"]
    for view in SELECTED:
        payloads.extend(OUT / view / name for name in GRAPH_FILES)
        payloads.extend(p for name in ("abstract-state.tsv", "erasure.tsv")
                        if (p := OUT / view / name).exists())
    result["payloads"] = {p.relative_to(OUT).as_posix(): digest(p) for p in payloads}
    if sources != generation_sources() or any(digest(ROOT / p) != h for p, h in prepared.items()):
        raise ValueError("inputs changed during generation; no new result manifest published")
    validate_generation(record=result)
    draft = OUT / "results.json---draft-v2"
    draft.write_text(json.dumps(result, indent=2) + "\n", encoding="utf8")
    draft.replace(OUT / "results.json")
    print(json.dumps(result["views"], indent=2))


if __name__ == "__main__":
    main()
