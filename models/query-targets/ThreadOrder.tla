----------------------------- MODULE ThreadOrder -----------------------------
\* Author: Carter Schonwald. A completed source-derived SC event graph.
\* A/B are event indices. B is permitted only after some A has occurred.
EXTENDS Naturals, Sequences
CONSTANTS Nodes, Edges, A, B, Bad
VARIABLES node, seen
Init == /\ node = 0 /\ seen = FALSE
Next == \E i \in DOMAIN Edges:
          /\ node = Edges[i][1]
          /\ (i \notin B \/ seen)
          /\ node' = Edges[i][2]
          /\ seen' = (seen \/ i \in A)
TypeOK == /\ node \in Nodes /\ seen \in BOOLEAN
NoDuplicate == node \notin Bad
=============================================================================
