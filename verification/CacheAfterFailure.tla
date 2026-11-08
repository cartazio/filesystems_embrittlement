----------------------- MODULE CacheAfterFailure -----------------------
EXTENDS WritebackRetry
\* Author: Carter Schonwald
\* Single existing mapped range; eviction and refill extend the retry fragment.
VARIABLES resident, reads
allvars == <<vars, resident, reads>>
CacheInit == Init /\ resident = TRUE /\ reads = <<>>
CacheWrite == Write /\ resident' = TRUE /\ UNCHANGED reads
CacheCrash == Crash /\ resident' = FALSE /\ UNCHANGED reads
BaseStep == /\ (Submit \/ Complete \/ Fail \/ Sync \/ Persist)
            /\ UNCHANGED <<resident, reads>>
Evict == /\ ~crashed /\ resident /\ ~dirty /\ ~pending
         /\ resident' = FALSE /\ UNCHANGED <<vars, reads>>
Read == /\ ~crashed /\ available /\ Len(reads) < 2
        /\ reads' = Append(reads, IF resident THEN cache ELSE device)
        /\ cache' = IF resident THEN cache ELSE device
        /\ resident' = TRUE
        /\ UNCHANGED <<device, durable, dirty, pending, epoch, cursor,
                       wrote, rewrote, failed, available, crashed, results>>
CacheNext == CacheWrite \/ CacheCrash \/ BaseStep \/ Evict \/ Read
CacheSpec == CacheInit /\ [][CacheNext]_allvars
CacheTypeOK == /\ TypeOK /\ resident \in BOOLEAN
               /\ reads \in Seq(0..1) /\ Len(reads) <= 2
PendingResident == (dirty \/ pending) => resident
\* Test a tempting application inference, not a filesystem requirement.
NoReadRegression == Len(reads) = 2 => reads[1] <= reads[2]
NoRegressionWithoutFailure == ~failed => NoReadRegression
\* Reachability query: a counterexample demonstrates an explicit repair path.
RepairNeverHappens == ~(rewrote /\ durable = 1 /\ results = <<"EIO", "OK">>)
=============================================================================
