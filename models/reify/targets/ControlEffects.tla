-------------------------- MODULE ControlEffects --------------------------
\* Author: Carter Schonwald.
\* Generated control graph under the explicitly selected abstract domain.
\* Not a concrete filesystem/storage or concurrent-kernel execution model.
EXTENDS Integers, Sequences, ControlEffectsData
CONSTANT Selected
VARIABLES node, seen, edge, unobservedFlush
vars == <<node,seen,edge,unobservedFlush>>
Init == /\ node = 1 /\ seen = {} /\ edge = 0 /\ unobservedFlush = FALSE
Next == \E e \in Edges:
          /\ e[2] = node
          /\ node' = e[3]
          /\ seen' = seen \cup e[4]
          /\ edge' = e[1]
          /\ unobservedFlush' = IF "observer" \in e[4] THEN FALSE
                                 ELSE unobservedFlush \/ ("flush" \in e[4])
TypeOK == /\ node \in 1..Len(States)
          /\ seen \subseteq Alphabet
          /\ edge \in 0..Cardinality(Edges)
          /\ unobservedFlush \in BOOLEAN
FlushReturnObserved == (States[node] = "returned") => ~unobservedFlush
NoSelected == Selected \notin seen
=============================================================================
