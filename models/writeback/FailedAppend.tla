------------------------- MODULE FailedAppend -------------------------
EXTENDS Naturals, Sequences
\* Author: Carter Schonwald. One failed aligned append, no later writes.
\* See notes/writeback-retry.txt for source mapping and experimental scope.
CONSTANT RecordOnSubmit
VARIABLES liveSize, recordedSize, durableSize, phase, sizeHandled,
          resident, errorPending, results, mounted, reads
vars == <<liveSize, recordedSize, durableSize, phase, sizeHandled,
          resident, errorPending, results, mounted, reads>>
Init == /\ liveSize = 1 /\ recordedSize = 1 /\ durableSize = 1
        /\ phase = "Initial" /\ sizeHandled = FALSE
        /\ resident = FALSE /\ errorPending = FALSE
        /\ results = <<>> /\ mounted = TRUE /\ reads = <<>>
AppendWrite == /\ phase = "Initial" /\ mounted
          /\ liveSize' = 2 /\ resident' = TRUE /\ phase' = "Dirty"
          /\ UNCHANGED <<recordedSize, durableSize, sizeHandled,
                         errorPending, results, mounted, reads>>
Submit == /\ phase = "Dirty" /\ phase' = "Submitted"
          /\ UNCHANGED <<liveSize, recordedSize, durableSize, sizeHandled,
                         resident, errorPending, results, mounted, reads>>
\* Can race with failed completion: submission and bookkeeping are distinct.
RecordSize == /\ phase \in {"Submitted", "Failed"} /\ ~sizeHandled
              /\ recordedSize' = IF RecordOnSubmit THEN liveSize ELSE recordedSize
              /\ sizeHandled' = TRUE
              /\ UNCHANGED <<liveSize, durableSize, phase, resident,
                             errorPending, results, mounted, reads>>
Fail == /\ phase = "Submitted" /\ phase' = "Failed"
        /\ errorPending' = TRUE
        /\ UNCHANGED <<liveSize, recordedSize, durableSize, sizeHandled,
                       resident, results, mounted, reads>>
\* Metadata publication after failed writeback can happen independently of fsync.
Publish == /\ phase = "Failed" /\ sizeHandled /\ mounted
           /\ durableSize # recordedSize /\ durableSize' = recordedSize
           /\ UNCHANGED <<liveSize, recordedSize, phase, sizeHandled,
                          resident, errorPending, results, mounted, reads>>
Sync == /\ phase = "Failed" /\ sizeHandled /\ mounted /\ Len(results) < 2
        /\ results' = Append(results, IF errorPending THEN "EIO" ELSE "OK")
        /\ durableSize' = IF errorPending THEN durableSize ELSE recordedSize
        /\ errorPending' = FALSE
        /\ UNCHANGED <<liveSize, recordedSize, phase, sizeHandled,
                       resident, mounted, reads>>
Evict == /\ phase = "Failed" /\ mounted /\ resident /\ resident' = FALSE
         /\ UNCHANGED <<liveSize, recordedSize, durableSize, phase,
                        sizeHandled, errorPending, results, mounted, reads>>
Read == /\ mounted /\ Len(reads) < 3
        /\ reads' = Append(reads, IF liveSize = 1 THEN "EOF"
                                 ELSE IF resident THEN "B" ELSE "Zero")
        /\ UNCHANGED <<liveSize, recordedSize, durableSize, phase,
                       sizeHandled, resident, errorPending, results, mounted>>
Unmount == /\ phase = "Failed" /\ sizeHandled /\ mounted
           /\ results = <<"EIO", "OK">>
           /\ durableSize' = recordedSize /\ mounted' = FALSE /\ resident' = FALSE
           /\ UNCHANGED <<liveSize, recordedSize, phase, sizeHandled,
                          errorPending, results, reads>>
Mount == /\ ~mounted /\ phase = "Failed" /\ phase' = "Remounted"
         /\ mounted' = TRUE /\ liveSize' = durableSize
         /\ UNCHANGED <<recordedSize, durableSize, sizeHandled, resident,
                        errorPending, results, reads>>
Next == AppendWrite \/ Submit \/ RecordSize \/ Fail \/ Publish \/ Sync \/ Evict \/ Read \/ Unmount \/ Mount
Spec == Init /\ [][Next]_vars
TypeOK == /\ liveSize \in 1..2 /\ recordedSize \in 1..2 /\ durableSize \in 1..2
          /\ phase \in {"Initial", "Dirty", "Submitted", "Failed", "Remounted"}
          /\ \A b \in {sizeHandled, resident, errorPending, mounted} : b \in BOOLEAN
          /\ results \in Seq({"EIO", "OK"}) /\ Len(results) <= 2
          /\ reads \in Seq({"EOF", "B", "Zero"}) /\ Len(reads) <= 3
RemountUsesDurableSize == phase = "Remounted" => liveSize = durableSize
NoSizeAheadOfRecord == durableSize <= recordedSize
\* Application hypothesis: a successful retry makes the visible size durable.
RetryStabilizesSize == results = <<"EIO", "OK">> => liveSize = durableSize
=============================================================================
