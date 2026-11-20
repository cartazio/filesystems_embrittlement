"""Author: Carter Schonwald. Extract source-level C control flow from a Git blob.

Statements/conditions retain exact source spans. Calls and macros remain opaque;
this is an unpreprocessed intraprocedural graph, not a transition-system proof.
Unsupported control structures fail rather than becoming fallthrough edges.
"""

import argparse
import json
import subprocess
from dataclasses import asdict, dataclass

import tree_sitter_c
from tree_sitter import Language, Node, Parser


def descendants(node: Node):
    yield node
    for child in node.named_children:
        yield from descendants(child)


def field(node: Node, name: str) -> Node:
    child = node.child_by_field_name(name)
    if child is None:
        raise ValueError(f"Missing {name} in {node.type} at {node.start_point}")
    return child


@dataclass
class Vertex:
    kind: str
    text: str
    start_byte: int
    end_byte: int
    line: int
    calls: list[str]


class Graph:
    def __init__(self, source: bytes):
        self.source = source
        self.vertices: list[Vertex] = []
        self.edges: list[tuple[int, int, str]] = []
        self.labels: dict[str, int] = {}
        self.jumps: list[tuple[int, str]] = []
        self.exit = self.add(None, "exit")

    def text(self, node: Node) -> str:
        return self.source[node.start_byte:node.end_byte].decode("utf-8")

    def add(self, node: Node | None, kind: str) -> int:
        calls = [] if node is None else [
            self.text(field(n, "function")) for n in descendants(node)
            if n.type == "call_expression"
        ]
        vertex = Vertex(kind, "" if node is None else self.text(node),
                        -1 if node is None else node.start_byte,
                        -1 if node is None else node.end_byte,
                        0 if node is None else node.start_point.row + 1, calls)
        self.vertices.append(vertex)
        return len(self.vertices) - 1

    def build(self, node: Node, following: int) -> int:
        kind = node.type
        if kind == "comment":
            return following
        if kind == "compound_statement":
            for child in reversed(node.named_children):
                following = self.build(child, following)
            return following
        if kind == "if_statement":
            branch = self.add(field(node, "condition"), "branch")
            yes = self.build(field(node, "consequence"), following)
            alternative = node.child_by_field_name("alternative")
            if alternative is not None and alternative.type == "else_clause":
                children = [n for n in alternative.named_children if n.type != "comment"]
                if len(children) != 1:
                    raise ValueError("Unexpected else structure")
                alternative = children[0]
            no = following if alternative is None else self.build(alternative, following)
            self.edges.extend([(branch, yes, "true"), (branch, no, "false")])
            return branch
        if kind == "labeled_statement":
            label = self.text(field(node, "label"))
            children = [n for n in node.named_children
                        if n.type not in {"statement_identifier", "comment"}]
            if len(children) != 1 or label in self.labels:
                raise ValueError("Unexpected label structure")
            target = self.build(children[0], following)
            self.labels[label] = target
            return target
        if kind == "goto_statement":
            vertex = self.add(node, kind)
            self.jumps.append((vertex, self.text(field(node, "label"))))
            return vertex
        if kind in {"return_statement", "expression_statement", "declaration"}:
            vertex = self.add(node, kind)
            target = self.exit if kind == "return_statement" else following
            self.edges.append((vertex, target, "return" if target == self.exit
                               and kind == "return_statement" else "next"))
            return vertex
        raise ValueError(f"Unsupported {kind} at {node.start_point}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("repository")
    parser.add_argument("revision")
    parser.add_argument("path")
    parser.add_argument("function")
    args = parser.parse_args()
    commit = subprocess.check_output(
        ["git", "-C", args.repository, "rev-parse", args.revision + "^{commit}"],
        text=True).strip()
    source = subprocess.check_output(
        ["git", "-C", args.repository, "show", commit + ":" + args.path])
    tree = Parser(Language(tree_sitter_c.language())).parse(source)
    matches = []
    for node in descendants(tree.root_node):
        if node.type != "function_definition":
            continue
        declarator = field(node, "declarator")
        while declarator.type != "identifier":
            declarator = field(declarator, "declarator")
        if source[declarator.start_byte:declarator.end_byte].decode() == args.function:
            matches.append(node)
    if len(matches) != 1 or matches[0].has_error:
        raise ValueError("Need exactly one error-free function definition")
    graph = Graph(source)
    entry = graph.build(field(matches[0], "body"), graph.exit)
    for origin, label in graph.jumps:
        graph.edges.append((origin, graph.labels[label], "goto " + label))
    print(json.dumps({"commit": commit, "path": args.path, "function": args.function,
                      "scope": "unpreprocessed statement-level control flow; opaque calls/macros/expressions",
                      "entry": entry, "exit": graph.exit,
                      "vertices": [asdict(v) for v in graph.vertices],
                      "edges": graph.edges}, indent=2))


if __name__ == "__main__":
    main()
