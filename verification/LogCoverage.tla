---------------------------- MODULE LogCoverage ----------------------------
EXTENDS Integers, FiniteSets
\* Author: Carter Schonwald
\* Abstract memoized fsync experiment motivated by commit 9573a365ff9f.
\* A token in coverage stands for ALL records needed to recover that new entry,
\* not merely its directory key. No extraction/refinement of C is claimed.
CONSTANT Mode
Entries == {"a", "b"}
VARIABLES live, epoch, loggedEpoch, coverage, durable, promised, acked, crashed
vars == <<live, epoch, loggedEpoch, coverage, durable, promised, acked, crashed>>
Init == /\ live = {} /\ epoch = 0 /\ loggedEpoch = -1
        /\ coverage = {} /\ durable = {} /\ promised = {}
        /\ acked = FALSE /\ crashed = FALSE
Create == /\ ~crashed
          /\ \E e \in Entries \ live : live' = live \cup {e}
          /\ epoch' = epoch + 1
          /\ UNCHANGED <<loggedEpoch, coverage, durable, promised, acked, crashed>>
\* An unrelated fsync visits this directory while resolving an old-name conflict.
Indirect == /\ ~crashed
            /\ loggedEpoch' = epoch
            /\ coverage' = IF Mode = "fixed" THEN live ELSE coverage
            /\ durable' = durable \cup coverage'
            /\ UNCHANGED <<live, epoch, promised, acked, crashed>>
Skip == loggedEpoch = epoch /\
        (IF Mode = "qualified" THEN live \subseteq coverage ELSE TRUE)
ExplicitFsync == /\ ~crashed
                 /\ coverage' = IF Skip THEN coverage ELSE live
                 /\ loggedEpoch' = epoch
                 /\ durable' = durable \cup coverage'
                 /\ promised' = live
                 /\ acked' = TRUE
                 /\ UNCHANGED <<live, epoch, crashed>>
BackgroundCommit == /\ ~crashed
                    /\ durable' = live
                    /\ UNCHANGED <<live, epoch, loggedEpoch, coverage,
                                   promised, acked, crashed>>
Crash == /\ ~crashed /\ crashed' = TRUE
         /\ UNCHANGED <<live, epoch, loggedEpoch, coverage, durable, promised, acked>>
Next == Create \/ Indirect \/ ExplicitFsync \/ BackgroundCommit \/ Crash
Spec == Init /\ [][Next]_vars
TypeOK == /\ live \subseteq Entries /\ coverage \subseteq live
          /\ durable \subseteq live /\ promised \subseteq live
          /\ epoch = Cardinality(live) /\ loggedEpoch \in -1..epoch
          /\ acked \in BOOLEAN /\ crashed \in BOOLEAN
AcknowledgedEntriesSurvive == (crashed /\ acked) => promised \subseteq durable
=============================================================================
