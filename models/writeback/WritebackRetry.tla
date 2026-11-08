------------------------ MODULE WritebackRetry ------------------------
EXTENDS Naturals, Sequences
\* Author: Carter Schonwald
\* Descriptive single-range buffered-overwrite fragment; see RetrySemantics.txt.
CONSTANT StopOnError
VARIABLES cache, device, durable, dirty, pending, epoch, cursor,
          wrote, rewrote, failed, available, crashed, results
vars == <<cache, device, durable, dirty, pending, epoch, cursor,
          wrote, rewrote, failed, available, crashed, results>>
Init == /\ cache = 0 /\ device = 0 /\ durable = 0
        /\ dirty = FALSE /\ pending = FALSE
        /\ epoch = 0 /\ cursor = 0
        /\ wrote = FALSE /\ rewrote = FALSE /\ failed = FALSE
        /\ available = TRUE /\ crashed = FALSE /\ results = <<>>
Write == /\ ~crashed /\ available /\ ~pending
         /\ (~wrote \/ (failed /\ ~rewrote))
         /\ cache' = 1 /\ dirty' = TRUE /\ wrote' = TRUE
         /\ rewrote' = IF wrote THEN TRUE ELSE rewrote
         /\ UNCHANGED <<device, durable, pending, epoch, cursor, failed,
                        available, crashed, results>>
Submit == /\ ~crashed /\ available /\ dirty /\ ~pending
          /\ dirty' = FALSE /\ pending' = TRUE
          /\ UNCHANGED <<cache, device, durable, epoch, cursor, wrote,
                         rewrote, failed, available, crashed, results>>
Complete == /\ ~crashed /\ pending
            /\ pending' = FALSE /\ device' = cache
            /\ UNCHANGED <<cache, durable, dirty, epoch, cursor, wrote,
                           rewrote, failed, available, crashed, results>>
Fail == /\ ~crashed /\ pending /\ ~failed
        /\ pending' = FALSE /\ failed' = TRUE /\ epoch' = 1
        /\ available' = ~StopOnError
        /\ UNCHANGED <<cache, device, durable, dirty, cursor, wrote,
                       rewrote, crashed, results>>
\* A quiescent fsync: preceding writeback has completed. Other paths excluded.
Sync == /\ ~crashed /\ ~pending /\ ~dirty /\ Len(results) < 2
        /\ IF ~available
              THEN /\ results' = Append(results, "Unavailable")
                   /\ UNCHANGED <<cursor, durable>>
              ELSE IF cursor # epoch
                   THEN /\ results' = Append(results, "EIO")
                        /\ cursor' = epoch /\ UNCHANGED durable
                   ELSE /\ results' = Append(results, "OK")
                        /\ durable' = device /\ UNCHANGED cursor
        /\ UNCHANGED <<cache, device, dirty, pending, epoch, wrote,
                       rewrote, failed, available, crashed>>
Persist == /\ ~crashed /\ device # durable /\ durable' = device
           /\ UNCHANGED <<cache, device, dirty, pending, epoch, cursor,
                          wrote, rewrote, failed, available, crashed, results>>
Crash == /\ ~crashed /\ crashed' = TRUE
         /\ cache' = durable /\ device' = durable
         /\ dirty' = FALSE /\ pending' = FALSE
         /\ UNCHANGED <<durable, epoch, cursor, wrote, rewrote, failed,
                        available, results>>
Next == Write \/ Submit \/ Complete \/ Fail \/ Sync \/ Persist \/ Crash
Spec == Init /\ [][Next]_vars
TypeOK == /\ cache \in 0..1 /\ device \in 0..1 /\ durable \in 0..1
          /\ epoch \in 0..1 /\ cursor \in 0..1
          /\ \A b \in {dirty, pending, wrote, rewrote, failed,
                        available, crashed} : b \in BOOLEAN
          /\ results \in Seq({"OK", "EIO", "Unavailable"})
          /\ Len(results) <= 2
RecoveredBytes == crashed => cache = durable
\* A hypothesis to refute, not a requirement imposed on the implementation.
RetryImpliesDurable == (results = <<"EIO", "OK">>) => durable = 1
=============================================================================
