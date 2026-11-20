------------------------------ MODULE SearchPair ------------------------------
EXTENDS Naturals, Sequences, ExportedAppend
\* Author: Carter Schonwald.
\* Consumer of the existing finite transition export, not a filesystem model.
CONSTANT FailedOnly
VARIABLES w, l, r, last, left, right
vars == <<w,l,r,last,left,right>>
Init == /\ w \in (IF FailedOnly THEN {5,6,7,8} ELSE DOMAIN Worlds)
        /\ l = 2 /\ r = 2 /\ last = "" /\ left = "" /\ right = ""
Next == \E a \in DOMAIN Alphabet:
          LET x == LeftTable[w][l][a] y == RightTable[w][r][a]
          IN /\ x[1] # 1 /\ y[1] # 1
             /\ l' = x[1] /\ r' = y[1] /\ left' = x[2] /\ right' = y[2]
             /\ last' = Alphabet[a] /\ UNCHANGED w
Spec == Init /\ [][Next]_vars
Agreement == left = right
EventuallyDistinguished == <>(left # right)
===============================================================================
