"""Author: Carter Schonwald. Z3 fixed-point queries over imported-C abstractions.

No path-length bound: these are finite-graph least fixed points. The input domain
still determines what values, effects, assumptions and correlations survive.
This consumes completed graphs; it does not establish C/kernel soundness.
"""
import argparse
import hashlib
import json
from collections import defaultdict, deque
from pathlib import Path

import z3
from c_effect_queries import ROOT, OUT, SELECTED, load, preimage_and_witness, validate_generation


def digest(path):
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def encode(nodes, edges, selected):
    width = max(1, max(nodes).bit_length())
    edge_width = max(1, max((e["id"] for e in edges), default=0).bit_length())
    node_sort, edge_sort, boolean = z3.BitVecSort(width), z3.BitVecSort(edge_width), z3.BoolSort()
    fp = z3.Fixedpoint()
    fp.set(engine="datalog", timeout=15000)
    edge = z3.Function("Edge", edge_sort, node_sort, node_sort, boolean, boolean, boolean, boolean)
    returned = z3.Function("Returned", node_sort, boolean)
    run = z3.Function("Run", node_sort, boolean, boolean, boolean)
    reachable = z3.Function("Reachable", node_sort, boolean)
    before = z3.Function("BeforeSelected", node_sort, boolean)
    found = z3.Function("SelectedReachable", boolean)
    bad_return = z3.Function("ReturnWithUnobservedFlush", boolean)
    relations = [edge, returned, run, reachable, before, found, bad_return]
    fp.register_relation(*relations)
    i = z3.Const("i", edge_sort)
    u, v = z3.Consts("u v", node_sort)
    pending, seen, flush, observer, chosen = z3.Bools("pending seen flush observer chosen")
    fp.declare_var(i, u, v, pending, seen, flush, observer, chosen)
    for e in edges:
        events = {x["kind"] for x in e["events"]}
        assert not {"flush", "observer"} <= events, "unordered combined event cannot encode order"
        fp.fact(edge(e["id"], e["source"], e["target"], "flush" in events,
                     "observer" in events, selected in events))
    for n, node in nodes.items():
        if node["status"] == "returned":
            fp.fact(returned(n))
    fp.fact(run(1, False, False))
    fp.rule(run(v, z3.If(observer, False, z3.Or(pending, flush)), z3.Or(seen, chosen)),
            [run(u, pending, seen), edge(i, u, v, flush, observer, chosen)])
    fp.rule(reachable(u), run(u, pending, seen))
    fp.rule(found(), run(u, pending, True))
    fp.rule(bad_return(), [run(u, True, seen), returned(u)])
    fp.rule(before(u), edge(i, u, v, flush, observer, True))
    fp.rule(before(u), [edge(i, u, v, flush, observer, chosen), before(v)])
    return fp, width, dict(reachable=reachable, predecessors=before,
                           selected_reachable=found, unobserved_flush_return=bad_return)


def reference(nodes, edges, selected):
    outgoing = defaultdict(list)
    for e in edges:
        outgoing[e["source"]].append(e)
    seen = {(1, False, False)}
    queue = deque(seen)
    while queue:
        node, pending, selected_seen = queue.popleft()
        for e in outgoing[node]:
            events = {x["kind"] for x in e["events"]}
            next_pending = False if "observer" in events else pending or "flush" in events
            target = (e["target"], next_pending, selected_seen or selected in events)
            if target not in seen:
                seen.add(target)
                queue.append(target)
    before = preimage_and_witness(nodes, edges, selected)
    return dict(reachable={n for n, _, _ in seen}, predecessors=set(before["predecessor_nodes"]),
                selected_reachable=any(selected_seen for _, _, selected_seen in seen),
                reachable_flush=any(pending for _, pending, _ in seen),
                unobserved_flush_return=any(pending and nodes[n]["status"] == "returned"
                                           for n, pending, _ in seen),
                witness=before["witness"])


def checked_query(fp, relation, folder, name, expected):
    # Export a RELATION query. to_string([R(freeVariable)]) can generate a
    # background assertion, which Datalog rejects; that is not an export format.
    script = "; Author: Carter Schonwald. Domain-selected finite graph.\n" + \
             "(set-option :fp.engine datalog)\n(set-option :timeout 15000)\n" + \
             fp.sexpr() + "\n(query " + relation.name() + ")\n"
    path = folder / (name + ".smt2")
    path.write_text(script, encoding="utf8")
    parsed = z3.Fixedpoint()
    parsed.set(engine="datalog", timeout=15000)
    queries = parsed.parse_file(str(path))
    assert len(queries) == 1
    verdict = parsed.query(queries[0])
    if verdict == z3.unknown:
        raise RuntimeError((name, parsed.reason_unknown()))
    # parse_file represents (query R) as R(Var(0),...,Var(n)). Querying that
    # APPLICATION existentially closes free indices and may reverse answer
    # columns. The RELATION query API returns columns in declaration order.
    query = queries[0]
    assert z3.is_app(query) and query.decl().name() == relation.name()
    assert query.num_args() == relation.arity()
    for i, arg in enumerate(query.children()):
        assert z3.is_var(arg) and z3.get_var_index(arg) == i
        assert arg.sort() == relation.domain(i)
    relation_verdict = parsed.query(query.decl())
    assert relation_verdict == verdict, (name, relation_verdict, verdict)
    answer = parsed.get_answer()
    (folder / (name + ".answer.smt2")).write_text(answer.sexpr() + "\n", encoding="utf8")
    api_verdict = fp.query(relation)
    assert verdict == api_verdict, (name, verdict, api_verdict)
    if isinstance(expected, set):
        variables = [z3.Const("query_arg_" + str(i), relation.domain(i)) for i in range(relation.arity())]
        rows = [row if isinstance(row, tuple) else (row,) for row in sorted(expected)]
        assert all(len(row) == len(variables) for row in rows)
        derived = z3.substitute_vars(answer, *variables)
        wanted = z3.Or([z3.And([variable == value for variable, value in zip(variables, row)]) for row in rows])
        comparison = z3.Solver()
        comparison.set(timeout=15000)
        comparison.add(z3.Xor(derived, wanted))
        proof = comparison.check()
        assert proof == z3.unsat, (name, proof)
        (folder / (name + ".equality.smt2")).write_text(comparison.to_smt2(), encoding="utf8")
        return dict(result=str(verdict), members=sorted(expected),
                    exact_reference_agreement=str(proof), source_sha3=digest(path))
    assert verdict == (z3.sat if expected else z3.unsat), (name, verdict, expected)
    return dict(result=str(verdict), source_sha3=digest(path))


def check(folder, selected, forbidden, forbidden_branches=()):
    nodes, all_edges, frontier = load(folder)
    if frontier:
        raise ValueError("unexpanded frontier; complete-graph query would be misleading")
    edge_ids = {e["id"] for e in all_edges}
    if not forbidden <= edge_ids:
        raise ValueError(("unknown forbidden edge IDs", sorted(forbidden - edge_ids)))
    known_branches = {x["detail"] for e in all_edges for x in e["events"] if x["kind"] == "branch"}
    if not set(forbidden_branches) <= known_branches:
        raise ValueError(("unknown branch annotation", sorted(set(forbidden_branches) - known_branches)))
    forbidden = forbidden | {e["id"] for e in all_edges
                             if any(x["kind"] == "branch" and x["detail"] in forbidden_branches
                                    for x in e["events"])}
    edges = [e for e in all_edges if e["id"] not in forbidden]
    fp, _, queries = encode(nodes, edges, selected)
    expected = reference(nodes, edges, selected)
    filter_key = hashlib.sha3_256(json.dumps(sorted(forbidden)).encode("utf8")).hexdigest()[:12]
    label = "z3" if not forbidden else "z3-filter-" + filter_key
    target = folder / label
    target.mkdir(parents=True, exist_ok=True)
    results = {name: checked_query(fp, relation, target, name, expected[name])
               for name, relation in queries.items()}
    # This is an annotated graph witness, not an extracted model of C values.
    witness = expected["witness"]
    if witness:
        assert witness[0]["source"] == 1
        assert all(a["target"] == b["source"] for a, b in zip(witness, witness[1:]))
        assert all(e["id"] not in forbidden for e in witness)
        assert any(x["kind"] == selected for x in witness[-1]["events"])
    report = dict(author="Carter Schonwald", z3_version=z3.get_version_string(),
                  emitter_sha3=digest(Path(__file__)), graph_run_sha3=digest(OUT / "results.json"),
                  engine="datalog", path_length_bound=None, selected_effect=selected,
                  forbidden_edges=sorted(forbidden), nodes=len(nodes), retained_edges=len(edges),
                  forbidden_branch_annotations=sorted(forbidden_branches),
                  inputs={name: digest(folder / name) for name in
                          ["nodes.tsv", "edges.tsv", "events.tsv", "frontier.tsv"]},
                  queries=results, annotated_graph_witness=witness,
                  order_query_has_reachable_flush=expected["reachable_flush"],
                  scope="least fixed points of this completed abstract graph; not C/kernel feasibility")
    (target / "results.json").write_text(json.dumps(report, indent=2) + "\n", encoding="utf8")
    return dict(queries={name: result["result"] for name, result in results.items()},
                reachable_nodes=len(results["reachable"]["members"]),
                predecessor_nodes=len(results["predecessors"]["members"]), output=str(target))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--view", choices=sorted(SELECTED))
    parser.add_argument("--forbid-edge", action="append", type=int, default=[])
    parser.add_argument("--forbid-branch", action="append", default=[],
                        help="exact branch detail from events.tsv; forbids it across all abstract states")
    args = parser.parse_args()
    if (args.forbid_edge or args.forbid_branch) and args.view is None:
        parser.error("conditions belong to one graph: --forbid-edge/--forbid-branch requires --view")
    validate_generation()
    views = {args.view: SELECTED[args.view]} if args.view else SELECTED
    results = {name: check(OUT / name, selected, set(args.forbid_edge), args.forbid_branch)
               for name, selected in views.items()}
    print(json.dumps(results, indent=2))


if __name__ == "__main__":
    main()
