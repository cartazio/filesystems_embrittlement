------------------------- MODULE FlushProtocol -------------------------
EXTENDS Naturals, FiniteSets
\* Author: Carter Schonwald
\* One update, two distinct atomic blocks, no I/O errors or overwrite reuse.
\* Storage may persist an issued write before or after ordinary completion.
\* Pref flushes completed writes before commit submission; Fua makes commit
\* persistent before its completion. No FIFO persistence assumption is made.
CONSTANTS Pref, Fua
VARIABLES pc, issued, completed, stable, crashed, acknowledged
vars == <<pc, issued, completed, stable, crashed, acknowledged>>
Blocks == {"data", "commit"}

Init == /\ pc = 0
        /\ issued = {}
        /\ completed = {}
        /\ stable = {}
        /\ crashed = FALSE
        /\ acknowledged = FALSE

IssueData == /\ ~crashed /\ pc = 0
             /\ issued' = issued \cup {"data"}
             /\ pc' = 1
             /\ UNCHANGED <<completed, stable, crashed, acknowledged>>
CompleteData == /\ ~crashed /\ pc = 1
                /\ completed' = completed \cup {"data"}
                /\ pc' = 2
                /\ UNCHANGED <<issued, stable, crashed, acknowledged>>
BeforeCommit == /\ ~crashed /\ pc = 2
                /\ stable' = IF Pref THEN stable \cup completed ELSE stable
                /\ pc' = 3
                /\ UNCHANGED <<issued, completed, crashed, acknowledged>>
IssueCommit == /\ ~crashed /\ pc = 3
               /\ issued' = issued \cup {"commit"}
               /\ pc' = 4
               /\ UNCHANGED <<completed, stable, crashed, acknowledged>>
CompleteCommit == /\ ~crashed /\ pc = 4
                  /\ completed' = completed \cup {"commit"}
                  /\ stable' = IF Fua THEN stable \cup {"commit"} ELSE stable
                  /\ acknowledged' = TRUE
                  /\ pc' = 5
                  /\ UNCHANGED <<issued, crashed>>
Persist == /\ ~crashed
           /\ \E b \in issued \ stable : stable' = stable \cup {b}
           /\ UNCHANGED <<pc, issued, completed, crashed, acknowledged>>
Crash == /\ ~crashed
         /\ crashed' = TRUE
         /\ issued' = {}
         /\ completed' = {}
         /\ pc' = 6
         /\ UNCHANGED <<stable, acknowledged>>
Next == IssueData \/ CompleteData \/ BeforeCommit \/ IssueCommit
        \/ CompleteCommit \/ Persist \/ Crash
Spec == Init /\ [][Next]_vars

TypeOK == /\ pc \in 0..6
          /\ issued \subseteq Blocks
          /\ completed \subseteq issued
          /\ stable \subseteq Blocks
          /\ crashed \in BOOLEAN
          /\ acknowledged \in BOOLEAN
\* Recovery accepts the update iff its commit block is persistent.
RecoverySafe == crashed => ("commit" \in stable => "data" \in stable)
AckDurable == (crashed /\ acknowledged) => Blocks \subseteq stable
=============================================================================
