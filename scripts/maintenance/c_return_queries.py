"""Author: Carter Schonwald. Relational return/outcome queries from imported code.

The interpreter supplies outcomes and final values. This backend only takes
closure of graph relations; it contains no fsync return-precedence equations.
"""
import json
from collections import defaultdict, deque
from pathlib import Path

import z3
from c_effect_queries import OUT, ROOT, ALPHABET, load, validate_generation
from c_effect_z3 import checked_query, digest, encode

KINDS = {"unknown": 0, "zero": 1, "nonzero": 2}


def inputs(folder):
    nodes, edges, frontier = load(folder)
    assert not frontier
    returns = []
    for line in (folder / "returns.tsv").read_text(encoding="utf8").splitlines():
        node, kind, origin = line.split("\t", 2)
        assert kind in KINDS and nodes[int(node)]["status"] == "returned"
        returns.append((int(node), kind, origin))
    assert {n for n, _, _ in returns} == {n for n, x in nodes.items() if x["status"] == "returned"}
    origins = {x["detail"] for e in edges for x in e["events"] if x["kind"] in {"opaque-zero", "opaque-nonzero"}}
    origins |= {origin for _, kind, origin in returns if kind == "nonzero"}
    legend = {origin: i for i, origin in enumerate(sorted(origins), 1)}
    effects = {name: i for i, name in enumerate(sorted(ALPHABET), 1)}
    result_rows = [(n, KINDS[k], legend[o] if k == "nonzero" else 0) for n, k, o in returns]
    outcome_rows, effect_rows = [], []
    for e in edges:
        for event in e["events"]:
            kind, detail = event["kind"], event["detail"]
            if kind in {"opaque-zero", "opaque-nonzero"}:
                outcome_rows.append((e["source"], e["target"], legend[detail], kind == "opaque-nonzero"))
            if kind in effects:
                effect_rows.append((e["source"], e["target"], effects[kind]))
    return nodes, edges, legend, effects, result_rows, outcome_rows, effect_rows


def reference(nodes, edges, results, outcomes, effects):
    outgoing = defaultdict(list)
    for e in edges:
        outgoing[e["source"]].append(e["target"])
    reachable = {1}
    queue = deque([1])
    while queue:
        for target in outgoing[queue.popleft()]:
            if target not in reachable:
                reachable.add(target)
                queue.append(target)
    after = {(dst, origin, nonzero) for src, dst, origin, nonzero in outcomes if src in reachable}
    queue = deque(after)
    while queue:
        node, origin, nonzero = queue.popleft()
        for target in outgoing[node]:
            fact = target, origin, nonzero
            if fact not in after:
                after.add(fact)
                queue.append(fact)
    terminal = {n: (kind, origin) for n, kind, origin in results}
    events_at = defaultdict(list)
    for src, _, effect in effects:
        events_at[src].append(effect)
    return dict(final_returns={(kind, origin) for n, kind, origin in results if n in reachable},
                return_after_outcome={(origin, nz, *terminal[n]) for n, origin, nz in after if n in terminal},
                effect_after_outcome={(origin, nz, effect) for n, origin, nz in after for effect in events_at[n]})


def analyze(folder):
    nodes, edges, origins, effects, result_rows, outcome_rows, effect_rows = inputs(folder)
    fp, width, basic = encode(nodes, edges, "flush")
    node_sort = z3.BitVecSort(width)
    origin_sort = z3.BitVecSort(max(1, len(origins).bit_length()))
    kind_sort = z3.BitVecSort(2)
    effect_sort = z3.BitVecSort(max(1, len(effects).bit_length()))
    boolean = z3.BoolSort()
    edge = z3.Function("Flow", node_sort, node_sort, boolean)
    terminal = z3.Function("Terminal", node_sort, kind_sort, origin_sort, boolean)
    outcome = z3.Function("Outcome", node_sort, node_sort, origin_sort, boolean, boolean)
    effect = z3.Function("Effect", node_sort, node_sort, effect_sort, boolean)
    after = z3.Function("AfterOutcome", node_sort, origin_sort, boolean, boolean)
    final = z3.Function("FinalReturn", kind_sort, origin_sort, boolean)
    returned_after = z3.Function("ReturnAfterOutcome", origin_sort, boolean, kind_sort, origin_sort, boolean)
    effect_after = z3.Function("EffectAfterOutcome", origin_sort, boolean, effect_sort, boolean)
    fp.register_relation(edge, terminal, outcome, effect, after, final, returned_after, effect_after)
    u, v = z3.Consts("return_u return_v", node_sort)
    origin, final_origin = z3.Consts("origin final_origin", origin_sort)
    nonzero = z3.Bool("outcome_nonzero")
    kind = z3.Const("return_kind", kind_sort)
    selected_effect = z3.Const("selected_effect", effect_sort)
    fp.declare_var(u, v, origin, final_origin, nonzero, kind, selected_effect)
    for e in edges:
        fp.fact(edge(e["source"], e["target"]))
    for row in result_rows:
        fp.fact(terminal(*row))
    for row in outcome_rows:
        fp.fact(outcome(*row))
    for row in effect_rows:
        fp.fact(effect(*row))
    fp.rule(after(v, origin, nonzero), [basic["reachable"](u), outcome(u, v, origin, nonzero)])
    fp.rule(after(v, origin, nonzero), [after(u, origin, nonzero), edge(u, v)])
    fp.rule(final(kind, origin), [basic["reachable"](u), terminal(u, kind, origin)])
    fp.rule(returned_after(origin, nonzero, kind, final_origin),
            [after(u, origin, nonzero), terminal(u, kind, final_origin)])
    fp.rule(effect_after(origin, nonzero, selected_effect),
            [after(u, origin, nonzero), effect(u, v, selected_effect)])
    expected = reference(nodes, edges, result_rows, outcome_rows, effect_rows)
    target = folder / "z3-returns"
    target.mkdir(parents=True, exist_ok=True)
    queries = dict(final_returns=final, return_after_outcome=returned_after, effect_after_outcome=effect_after)
    checked = {name: checked_query(fp, relation, target, name, expected[name]) for name, relation in queries.items()}
    by_id = {n: text for text, n in origins.items()}
    by_kind = {n: text for text, n in KINDS.items()}
    by_effect = {n: text for text, n in effects.items()}
    decoded = dict(final_returns=[dict(kind=by_kind[k], origin=by_id.get(o))
                                 for k, o in sorted(expected["final_returns"])],
                   return_after_outcome=[dict(earlier=by_id[o], earlier_nonzero=nz,
                                              returned_kind=by_kind[k], returned_origin=by_id.get(r))
                                         for o, nz, k, r in sorted(expected["return_after_outcome"])],
                   effect_after_outcome=[dict(earlier=by_id[o], earlier_nonzero=nz, later_effect=by_effect[e])
                                         for o, nz, e in sorted(expected["effect_after_outcome"])])
    report = dict(author="Carter Schonwald", z3_version=z3.get_version_string(),
                  emitter_sha3=digest(Path(__file__)), query_helper_sha3=digest(ROOT / "scripts/maintenance/c_effect_z3.py"),
                  graph_run_sha3=digest(OUT / "results.json"),
                  inputs={name: digest(folder / name) for name in ["nodes.tsv", "edges.tsv", "events.tsv", "returns.tsv", "frontier.tsv"]},
                  origins=by_id, return_kinds=by_kind, effects=by_effect,
                  checked_relations=checked, **decoded,
                  scope="zero/nonzero outcome classes, not exact errno; origin is a call site, not a dynamic equality identity; zero provenance is path-local")
    (target / "results.json").write_text(json.dumps(report, indent=2) + "\n", encoding="utf8")
    return decoded


def main():
    validate_generation()
    decoded = analyze(OUT / "outcomes")
    print(json.dumps(decoded["final_returns"], indent=2))


if __name__ == "__main__":
    main()
