----------------------------- MODULE ExploreJoin -----------------------------
EXTENDS Integers, FiniteSets, ExtractedJoin
\* Author: Carter Schonwald. One conditional iteration, no host IO.
\* Integer profiles are <old, live, offset, entry_pos, submit_pos, partial_pos>.
Profiles == {<<0,0,0,0,0,0>>, <<4096,8192,4096,4096,8192,6144>>,
             <<4096,6144,6144,4096,8192,6144>>, <<8192,4096,5000,8192,12288,10240>>,
             <<4096,8192,7000,4096,8192,6144>>}
Controls == [map_rc : {0,-5,-11,-12,-28}, submit_rc : {0,-5}, partial_rc : {0,-5},
             progress : {0,1}, emergency : {0,1}, free_clusters : {0,3},
             more : {0,1}, dirty_rc : {0,-30}]
World(c,p) == [old |-> p[1], live |-> p[2], offset |-> p[3], entry_pos |-> p[4],
               submit_pos |-> p[5], partial_pos |-> p[6], map_rc |-> c.map_rc,
               submit_rc |-> c.submit_rc, partial_rc |-> c.partial_rc, progress |-> c.progress,
               emergency |-> c.emergency, free_clusters |-> c.free_clusters,
               more |-> c.more, dirty_rc |-> c.dirty_rc]
VARIABLES a, answer
vars == <<a,answer>>
Init == /\ a \in {World(c,p) : c \in Controls, p \in Profiles}
        /\ answer = [tag |-> "start", edge |-> "", x |-> 0, y |-> 0]
Next == /\ answer.tag = "start" /\ answer' \in Exits(a) /\ UNCHANGED a
Spec == Init /\ [][Next]_vars
UniqueExit == Cardinality(Exits(a)) = 1
\* x,y mean helper return and recorded size for via/early, progress and
\* start_pos for again. An early return stutters the projected size.
FailedAndCrossed == /\ answer.tag \in {"via","early"}
                    /\ answer.x < 0 /\ a.old <= a.offset /\ a.offset < answer.y
ExactBackward == answer.tag # "start" => (FailedAndCrossed <=> Back(a))
ErrorCannotCross == ~FailedAndCrossed
==============================================================================
