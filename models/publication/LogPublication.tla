------------------------- MODULE LogPublication -------------------------
EXTENDS Naturals
\* Author: Carter Schonwald
\* One log generation, one indirect logger, one publishing task and one waiter.
\* Abstract controls correspond to distinct C obligations, not extracted code.
CONSTANTS WaitWriters, DurableGate, CompleteCoverage
VARIABLES writerPC, active, inodeMarked, coverage, published, diskCoverage,
          acknowledged, crashed
vars == <<writerPC, active, inodeMarked, coverage, published, diskCoverage,
          acknowledged, crashed>>
Init == /\ writerPC = 0 /\ active = FALSE /\ inodeMarked = FALSE
        /\ coverage = FALSE /\ published = FALSE /\ diskCoverage = FALSE
        /\ acknowledged = FALSE /\ crashed = FALSE
Begin == /\ ~crashed /\ writerPC = 0
         /\ active' = TRUE /\ writerPC' = 1
         /\ UNCHANGED <<inodeMarked, coverage, published, diskCoverage,
                        acknowledged, crashed>>
MarkInode == /\ ~crashed /\ writerPC = 1
             /\ inodeMarked' = TRUE /\ writerPC' = 2
             /\ UNCHANGED <<active, coverage, published, diskCoverage,
                            acknowledged, crashed>>
CollectDependencies == /\ ~crashed /\ writerPC = 2
                       /\ coverage' = CompleteCoverage /\ writerPC' = 3
                       /\ UNCHANGED <<active, inodeMarked, published,
                                      diskCoverage, acknowledged, crashed>>
EndWriter == /\ ~crashed /\ writerPC = 3
             /\ active' = FALSE /\ writerPC' = 4
             /\ UNCHANGED <<inodeMarked, coverage, published, diskCoverage,
                            acknowledged, crashed>>
Publish == /\ ~crashed /\ inodeMarked /\ ~published
           /\ (~WaitWriters \/ ~active)
           /\ diskCoverage' = coverage /\ published' = TRUE
           /\ UNCHANGED <<writerPC, active, inodeMarked, coverage,
                          acknowledged, crashed>>
FsyncShortcut == /\ ~crashed /\ inodeMarked /\ ~acknowledged
                 /\ (~DurableGate \/ published)
                 /\ acknowledged' = TRUE
                 /\ UNCHANGED <<writerPC, active, inodeMarked, coverage,
                                published, diskCoverage, crashed>>
Crash == /\ ~crashed /\ crashed' = TRUE
         /\ UNCHANGED <<writerPC, active, inodeMarked, coverage, published,
                        diskCoverage, acknowledged>>
Next == Begin \/ MarkInode \/ CollectDependencies \/ EndWriter
        \/ Publish \/ FsyncShortcut \/ Crash
Spec == Init /\ [][Next]_vars
TypeOK == /\ writerPC \in 0..4
          /\ <<active, inodeMarked, coverage, published, diskCoverage,
                acknowledged, crashed>> \in [1..7 -> BOOLEAN]
AckSafe == (crashed /\ acknowledged) => diskCoverage
=============================================================================
