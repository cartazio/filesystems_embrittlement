---------------------------- MODULE ObservePair ----------------------------
EXTENDS Naturals, Sequences, ExportedAppend
\* Author: Carter Schonwald. Check two machines under the SAME world and word.
\* Table entry 1 is the outside-domain sink, NOT an errno or disagreement.
VARIABLES world, pc, ls, rs, la, ra
vars == <<world,pc,ls,rs,la,ra>>
Init == /\ world \in DOMAIN Worlds /\ pc = 1 /\ ls = 2 /\ rs = 2
        /\ la = "" /\ ra = ""
Next == /\ pc <= Len(Input)
        /\ LET a == Input[pc]
               l == LeftTable[world][ls][a]
               r == RightTable[world][rs][a]
           IN /\ ls' = l[1] /\ la' = l[2] /\ rs' = r[1] /\ ra' = r[2]
        /\ pc' = pc+1 /\ UNCHANGED world
Spec == Init /\ [][Next]_vars
Terminal == pc = Len(Input)+1
Distinguished == ls # 1 /\ rs # 1 /\ la # ra
ExactBackward == Terminal => (Distinguished <=> world \in Predicted)
Agreement == Terminal => ~Distinguished
=============================================================================
