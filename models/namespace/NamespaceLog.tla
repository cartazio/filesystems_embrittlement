------------------------- MODULE NamespaceLog -------------------------
EXTENDS Naturals, FiniteSets
\* Author: Carter Schonwald
\* Abstract ancestor-selection experiment, NOT extracted Btrfs C semantics.
\* One file, one alias per containing directory, fixed namespace during fsync.
CONSTANTS N, Mode
Dirs == 0..(N - 1)
RECURSIVE Anc(_, _)
Anc(p, d) == IF d = 0 THEN {0} ELSE {d} \cup Anc(p, p[d])
Closed(p, ds) == \A d \in ds : Anc(p, d) \subseteq ds
VARIABLES parent, aliases, chosen, phase, todo, logDirs,
          durableDirs, durableRefs, acked, recovered
vars == <<parent, aliases, chosen, phase, todo, logDirs,
          durableDirs, durableRefs, acked, recovered>>

Init == /\ parent \in [Dirs -> Dirs]
        /\ parent[0] = 0
        /\ \A d \in Dirs \ {0} : parent[d] < d
        /\ aliases \in (SUBSET Dirs) \ {{}}
        /\ chosen \in aliases
        /\ durableDirs \in {ds \in SUBSET Dirs : 0 \in ds /\ Closed(parent, ds)}
        /\ durableRefs = {}
        /\ phase = "idle"
        /\ todo = {}
        /\ logDirs = {}
        /\ acked = FALSE
        /\ recovered = {}

Start == /\ phase = "idle"
         /\ todo' = CASE Mode = "single" -> {chosen}
                         [] Mode = "all" -> aliases
                         [] Mode = "full" -> {}
         /\ logDirs' = IF Mode = "full" THEN Dirs ELSE {}
         /\ phase' = "logging"
         /\ UNCHANGED <<parent, aliases, chosen, durableDirs,
                        durableRefs, acked, recovered>>
Collect == /\ phase = "logging"
           /\ \E d \in todo : /\ todo' = todo \ {d}
                                /\ logDirs' = logDirs \cup Anc(parent, d)
           /\ UNCHANGED <<parent, aliases, chosen, phase, durableDirs,
                          durableRefs, acked, recovered>>
Publish == /\ phase = "logging" /\ todo = {}
           /\ durableDirs' = durableDirs \cup logDirs
           /\ durableRefs' = aliases
           /\ acked' = TRUE
           /\ phase' = "done"
           /\ UNCHANGED <<parent, aliases, chosen, todo, logDirs, recovered>>
\* A background full commit can hide an insufficient selective log.
BackgroundCommit == /\ phase # "recovered"
                    /\ durableDirs' = Dirs
                    /\ durableRefs' = aliases
                    /\ UNCHANGED <<parent, aliases, chosen, phase, todo,
                                   logDirs, acked, recovered>>
CrashRecover == /\ phase # "recovered"
                /\ recovered' = {d \in durableRefs :
                                     Anc(parent, d) \subseteq durableDirs}
                /\ phase' = "recovered"
                /\ todo' = {}
                /\ logDirs' = {}
                /\ UNCHANGED <<parent, aliases, chosen, durableDirs,
                               durableRefs, acked>>
Next == Start \/ Collect \/ Publish \/ BackgroundCommit \/ CrashRecover
Spec == Init /\ [][Next]_vars
TypeOK == /\ durableDirs \subseteq Dirs /\ Closed(parent, durableDirs)
          /\ durableRefs \subseteq aliases /\ todo \subseteq aliases
          /\ logDirs \subseteq Dirs /\ recovered \subseteq aliases
          /\ acked \in BOOLEAN
SelectedSurvives == (phase = "recovered" /\ acked) => chosen \in recovered
AllLinksSurvive == (phase = "recovered" /\ acked) => aliases \subseteq recovered
NoAckedCrash == ~(phase = "recovered" /\ acked)
=============================================================================
