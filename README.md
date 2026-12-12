# Filesystems embrittlement
Author: Carter Schonwald

Descriptive formal specifications of actual Btrfs, ext4, and XFS behavior:
normal operations, failures, retries, cache state, persistence, and recovery.
Use the specifications to derive experiments and investigate improvements.

Start the specification at
[Filesystem semantics specification, working draft v2](filesystem_spec_v2_20261111T173242NYC_01d35a82c4fa.txt).
It currently defines error-sequence notification, its file-level connection,
block-cache persistence obligations, partial ext4 synchronization composition,
and a checked calculation. Full filesystem-operation paths remain incomplete;
the draft marks those gaps rather than treating this component as the whole task.

Read [research direction and discussion notes](notes/research-direction.txt)
for the intended component reference, representation discussion, corrections,
source links, current implementation boundaries, and continuation context.

## Working material

| Folder | Contents |
| --- | --- |
| [`models/reify/`](models/reify/README.md) | `corecord-ir`: standalone Cabal library for local ANF, jump-only control, and a small-step machine |
| `models/writeback/` | Active TLA+ failure/retry and cache-read models with checker configurations |
| `models/operational/` | Source-based Haskell component definitions, compositions, and C differential checks |
| `models/flush/`, `coverage/`, `publication/`, `namespace/` | Earlier bounded models; namespace also contains the Lean lemma |
| `notes/` | Source traces, findings, assumptions, and verification records |
| `scripts/guest/` | QEMU launcher and Linux fault-injection probe |
| `scripts/windows/` | Host virtualization setup and NVMe query experiment |
| `evidence/nvme/` | Device Identify captures |
| `archive/` | Earlier experiment and historical checkpoint, clearly separated from current work |

Start with [writeback/retry findings](notes/writeback-retry.txt) and
[storage/kernel investigation](notes/storage-and-kernel-investigation.txt).

## Current experimental result

The first completed probe on Alpine Linux **6.18.60-0-virt** observed the same
sequence on ext4, XFS, and Btrfs: failed-write `fsync` returned EIO; after
healing the device, `fsync` returned zero; buffered read returned the new
4096-byte payload; after `POSIX_FADV_DONTNEED`, read returned the old payload.
Each used a fresh 512 MiB image and dm-flakey `error_writes`; all three exited
zero and detached their mounts/maps/loops. These are one run per filesystem,
not a power-loss test or an exhaustive comparison. Reproduce with
`scripts/guest/probe_writeback.py` inside the disposable Linux guest.

The append variant exposed a difference after a **clean remount**: all three
initially reported an enlarged 8192-byte file after the failed append, but
ext4 retained size8192 with a zero-filled second block; XFS and Btrfs returned
to size4096 and EOF at the append offset. Reproduce with
`probe_writeback.py FILESYSTEM --operation append --remount`. This does not
establish the corresponding crash-recovery behavior.

The inspected Linux source revision is
`fa4ad798f6f681031775266044ba1b0cf3c670bd`; do not conflate it with the guest build.

## Running models

`BtrfsLogAttachment.attachEntry` defines one iteration of the logging tail:
unlink context entry, mark LOGGED, test COMPLETE, lock/retest if incomplete,
set PENDING and increment the transaction counter if still incomplete, then
drop the context reference. `CheckLogAttachment.hs` composes it with removal,
including removal between the two completion reads and the bit/counter gap.
It does not implement the preceding inode/extent/checksum logging operations.

`FileWriteback.expandMappingWait` expands mapping-wide writeback waits into
range waiting followed by mapping flag consumption. `CheckMappingErrors.hs`
calculates the distinction from per-file errseq observation, EIO-over-ENOSPC
precedence, and a competing flag clearer. Its range is an empty-writeback
fixture; the check does not substitute for folio completion semantics.

`CheckBtrfsFailureComposition.hs` connects the Btrfs fsync caller, ordered
waiting, error objects and failed finalizer in two selected schedules. With a
mapping error available, fsync returns EIO before finalization; if an intervening
observer consumes it, the COW-error flag instead forces a COMPLETE wait and the
extent's IOERR still produces EIO after map cleanup. The fixture has no remaining
dirty/writeback folios, uses one unlogged ordinary COW extent, and schedules the
worker explicitly. Its unlogged extent starts with no transaction pending
obligation (unlike the separate removal-accounting fixture).
The checker also establishes that the first full fsync
leaves exactly the standalone observer's modeled object state, then feeds that
state into the second fsync: EIO twice without a new write or error publication.
This is an SC caller composition, not a kernel execution or a weak-memory proof.
Moving finalization before traversal lookup instead reaches logging: the
extent has left the tree but remains alive through the log-context reference.
The checker retains that unexpanded continuation and does not invent its result.

`BtrfsCompletion.hs` defines error marking and ordered-extent removal as named
composed phases. Its `finishIO` also defines byte completion, IO_DONE publication,
failure reporting and worker queueing; `CheckOrderedIO.hs` demonstrates that a
queued finalizer and IO_DONE do not satisfy a COMPLETE waiter.
`finishIfAlreadyFailed` defines the early-IOERR finalizer branch;
`CheckFailedFinalizer.hs` connects failed I/O to map dropping, conditional
reservation cleanup, COMPLETE publication and reference drops. Non-IOERR entry
returns an explicitly unhandled branch, not a successful finalization result.
`OrderedRemovalObject.hs` gives executable SC meanings for a
single live extent's effects; `CheckOrderedRemoval.hs` inserts an observer
between COMPLETE publication and transaction-counter discharge, and checks
predicate-level suspension/resumption. `OrderedErrorObject.hs` connects error
marking to the existing mapping/file/superblock meanings instead of its local
publication counter. `CheckOrderedError.hs` schedules observation before and
after publication and checks that repeated marking does not republish. These
are component schedules, not claims that all surrounding kernel callers admit
those schedules. Typecheck each checker with `ghc -Wall -Werror -fno-code`,
then execute with `runghc` from `models/operational/`. The readable derivation
is `notes/ordered-completion-derivation.tex`; per-operation consistency and
interpretation boundaries are in `notes/ordered-completion-semantics.txt`.

`BtrfsOrdered.hs` expands the Btrfs caller's ordered-write start and ordered
range wait into the shared `FileWriteback.Program`. Use `expandOrdered .
expandBtrfs` to compose them; final file-error observation also uses the common
`ObserveError` interaction. The range definition specializes to fsync's whole
file. It preserves plug cleanup, immediate return on initial submission error,
continued ordered-extent traversal after mapping writeback errors, per-extent
COMPLETE waits and IOERR checks, and writeback-error return precedence. Direct
extents skip the additional per-extent writeback start. That additional start's
return is discarded by the source. Lookup/refcount effects, write submission,
mapping error consumption and the COMPLETE producer remain open interactions.
`CheckBtrfsOrdered.hs` checks these branches with two supplied extents and the
caller expansion. Typecheck with `ghc -Wall -Werror -fno-code
CheckBtrfsOrdered.hs`, then run it with `runghc` in `models/operational/`.
These are controlled witnesses, not an expanded-helper C comparison.

`BtrfsFsync.hs` defines the pinned `btrfs_sync_file` caller, including its
full-file range, direct-I/O lock convention, two ordered-write starts,
full/zoned versus fast waiting, COW-error handling, log decisions, transaction
fallback, cleanup and final writeback-error observation. Zoned waiting does
not set `full_sync`: a later fallback still ends the handle, waits again, and
attaches through the transaction barrier. Logging failures can be superseded
by a successful fallback; -ENOENT from the barrier means success before the
final cursor check. `CheckBtrfsFsync.hs` exercises these distinctions and early
error precedence with supplied helper responses. Typecheck with
`ghc -Wall -Werror -fno-code CheckBtrfsFsync.hs`, then `runghc
CheckBtrfsFsync.hs`, in `models/operational/`. Ordered extents, log context
effects and transaction implementations remain explicit helper boundaries.

The Btrfs caller also has an original-C differential check:
`uv run scripts/maintenance/check_ext4_translation.py KERNEL_CHECKOUT
--filesystem btrfs`. It extracts the unchanged function at the pinned revision,
then compares ordered helper calls, scratch-buffer cleanup and return values
with `CheckBtrfsC.hs`. Controlled environments vary Boolean branch contexts,
logging/fallback responses and individual error-return boundaries. C assertions
check full-file range normalization and the transaction's in-fsync flag.
The C stubs replace helper implementations; context/list assertions and trace
hooks are omitted. This checks caller transcription, not helper feasibility,
concurrent behavior, or a connected Btrfs object model. The generated C and
executable remain in ignored `.generated/btrfs-translation/`.

`BioFlushMachine.hs` connects `BioFlush.flushStep` to `BlockFlushQueue` for
empty, unchained BIOs on one device. Submission applies the existing filter
and request policy; queue completion ends the corresponding BIO and signals
its installed completion object. Waiting is disabled until notification, then
consumes it before reading status. `CheckBioFlushMachine.hs` drives three
callers: one flush completes successfully, then a shared flush fails for the
other two; the latter callers cannot resume after the first completion. It
also checks inline no-cache completion. Typecheck with
`ghc -Wall -Werror -fno-code CheckBioFlushMachine.hs`, then run with `runghc`
from `models/operational/`. This is a composed witness, not exhaustive graph
exploration. Submission validation/allocation succeed, objects stay live,
memory is SC, and completion callback effects are folded into the queue's
locked transition. Reentrant cached-device completion during submission is
not separately exposed. Device completion is still an external action;
physical persistence and the general data-BIO path are unresolved.

`BlockFlushQueue.hs` adds a queue-role projection of `blk-flush.c`'s two
lists: pending members, the running flush batch, and sequenced data in flight.
It reuses `BlockFlush` phase transitions. A flush batch can serve one request's
preflush and another's postflush; a failed shared flush terminates both at their
respective phases. Completion marks the running batch idle before advancing
its members, and each member can kick the next batch inside that same locked
transition. The 5*HZ threshold is a jiffies comparison at kick sites, not an
invented autonomous timer. The model takes that threshold as a parameter.
Typecheck `CheckBlockFlushQueue.hs` with `ghc -Wall -Werror -fno-code`, then
run it with `runghc`, from `models/operational/`. Checks cover mixed-phase
failure fanout, data failure, deadline deferral, wrap comparison, and a new
flush issued between two old batch members' endings. These are source-derived
component witnesses, not a differential C or exhaustive concurrency check.
Effects describe queueing and ending requests, not physical dispatch or
persistence. Request references/tags, driver/failfast flag propagation and BIO
restoration remain outside this projection; `finishFlush` accepts the status
after the final-reference path has applied the saved status. Its restricted
connection to empty BIOs is implemented in `BioFlushMachine` above.

`ExploreBlockFlushQueue.hs` explores all enabled insertion and completion
choices for two one-shot requests across preflush/data/postflush request
classes, keeping cache/FUA features fixed within each graph. It also explores
three full preflush/data/postflush requests. Completion statuses are OK or
IOERR; time is fixed before the deadline. It checks lifecycle partitioning,
phase/list membership, no duplicate completion, no unfinished dead ends, and
that every failed flush ends exactly its ordered batch without advancing a
member to data. It prints a shortest mixed-pre/post batch witness and the
two-request terminal status space. Typecheck with
`ghc -Wall -Werror -fno-code ExploreBlockFlushQueue.hs`, then run with
`runghc ExploreBlockFlushQueue.hs` in `models/operational/`. Graph exhaustion
is required; the state budget reports incompleteness if reached. These checks
establish properties of the queue projection in the stated finite environments,
not kernel conformance, device recovery, or progress under an unfair scheduler.

`BioFlush.hs` connects ext4's device flush and XFS's file-data-target flush to
the `blkdev_issue_flush`/`bio_await` wrapper: initialize an empty preflush BIO,
initialize its completion, install private data/callback, set SYNC, submit,
wait, then translate the final block status. Its explicit residual steps permit
completion during submission as well as afterward. `CheckBioFlush.hs` composes
the callers with this wrapper and the `BlockFlush` filter/policy, using supplied
device-completion timing/status. It checks device selection and callback/wait
ordering. Submission validation, real shared queues and physical persistence
remain outside that witness. Typecheck before running it with `runghc`.

`BlockFlush.hs` defines the early flush-BIO filter, per-request PREFLUSH/DATA/
POSTFLUSH selection and phase completion behavior from the pinned block layer.
It distinguishes immediate completion, direct data dispatch, data followed by
postflush, and requests consumed by flush sequencing. A phase failure ends the
sequence instead of executing later phases. Shared batching is represented
separately in `BlockFlushQueue`; tag lifetime and actual device persistence
remain unresolved.
Typecheck and run `CheckBlockFlush.hs` from `models/operational/`. The original
`blk_insert_flush` C body is also checked against the model's disposition,
driver flags, initial sequence mask, data-in-flight increment and immediate
completion with:

```powershell
uv run scripts/maintenance/check_ext4_translation.py KERNEL_CHECKOUT --component block-flush
```

The C harness stubs the downstream queue helpers. Its exhaustive Boolean input
combinations check local control flow, not reachability of every flag/configuration
combination in the full submission path. Generated output stays in `.generated/`.

For an actual shared-state reachability calculation, run from
`models/operational/`:

```powershell
ghc -Wall -Werror -fno-code ExploreErrorMachine.hs
runghc ExploreErrorMachine.hs
```

`ErrorMachine.hs` gives the error publisher and file observer explicit residual
operations with their captured values, named mappings/superblocks/files, file
lock ownership and actor identities. `publicationStep` and `observationStep`
in `FileWriteback.hs` define the residual control flow once: ordinary programs
iterate these steps; the graph interpreter schedules them against named shared
objects. Both reuse `Errseq` transitions. This is a manually defined source
semantics, not automatic extraction of arbitrary Haskell continuations.
`StateGraph.hs` explores enabled transitions and retains BFS witness links.
A state-budget cutoff is reported as incomplete, never as a passing check.
The explorer computes terminal observer outcomes for one EIO publisher and
two observers: a shared file cursor admits (EIO,0), (0,EIO), (0,0); separate
file cursors additionally admit (EIO,EIO). It checks for unfinished dead ends
and leaked file locks, replays each terminal state's witness through ordinary
`Program` execution, and prints a witness. Objects remain live/fixed; memory
operations are SC. This is an error-subsystem graph, not the full filesystem.

`models/operational/FileWriteback.hs` composes the ext4 and XFS caller
definitions with the common write-and-wait path. Further expansions expose
mapping page-count reads, error publication/observation through `Errseq`,
successive folio batches, folio writeback-bit rechecks, and shared wait-queue
registration/notification. The component graph is incomplete: submission,
RCU batch lookup, filesystem log/transaction internals, object identity and
weak-memory behavior still have unresolved boundaries. Check programs state
their narrower assumptions; a passing witness is not full-kernel conformance.

`XfsFsync.hs` transcribes `xfs_file_fsync`, keeping the shutdown query,
truncation-flag mutation, optional log force, and data-target flush distinct.
It expands through the same write-and-wait definition as ext4. Both callers
share only the `LinuxResult` value representation, not filesystem semantics.
Run the source-extraction differential check with:

```powershell
uv run scripts/maintenance/check_ext4_translation.py KERNEL_CHECKOUT --filesystem xfs
```

The runner's historical filename is retained; it supports both filesystems.
Its parser view normalizes the kernel's `STATIC` macro without changing byte
offsets; the C compiler receives the original extracted source bytes. The XFS
check compares ordered helper calls, `datasync` forwarding, and results over
supplied boundary-response combinations. It does not validate helper effects,
response feasibility, or concurrency. Generated files stay in `.generated/`.

`XfsLog.hs` expands the regular-file caller's synchronous log force through
inode sequence selection, CIL-to-LSN handoff, iclog state decisions, one-time
EAGAIN retry, buffer-LSN reuse detection, and wait/shutdown checks. CIL push,
iclog force, and lock/wait primitives remain open interactions. From
`models/operational/`, typecheck `CheckXfsLog.hs` with `ghc -Wall -Werror
-fno-code CheckXfsLog.hs`, then run `runghc CheckXfsLog.hs`. These composed
branch witnesses are not a differential C check of the expanded log helpers.

Apply `expandCilForce` after `expandLogForce` to expand the CIL-to-LSN handoff.
`cilStep` retains explicit traversal state and the selected LSN across restarts;
the ordinary program iterates that same step definition. The traversal reads
the committing list under `xc_push_lock`, waits for unassigned older commit
LSNs, and retries pending dirty pushes. Actual CIL writer execution remains an
open interaction. `CheckXfsCil.hs` checks controlled traversal/restart cases
(typecheck before `runghc`); it does not establish that every supplied context
configuration is reachable. In particular its local-retention fixture is
explicitly a control-flow check, not a feasible concurrent writer claim.

`models/operational/Ext4Fsync.hs` transcribes the pinned source's
`ext4_sync_file` caller control flow into typed, suspended call requests.
It leaves writeback, journal, flush and error-cursor implementations unresolved;
it does not claim a complete filesystem semantics. Each request can later be
interpreted by a stateful subsystem, preserving effects even when an earlier
error takes precedence in the syscall return value.

From `models/operational/`, check with
`ghc --make -Wall -Werror -fno-code ExploreExt4.hs Ext4Fsync.hs`, then run
`runghc ExploreExt4.hs`. Checked with GHC 9.14.1. The explorer enumerates 329
supplied boundary-outcome executions, not proven-feasible kernel traces.
Its targeted check preserves ENOSPC from the journal while still executing a
flush returning EIO and a final error-cursor check returning EROFS. This is
a control-flow/error-precedence check, not a measured kernel scenario.

The caller transcription also has a differential check against the original C:

```powershell
uv run scripts/maintenance/check_ext4_translation.py C:/Users/carte/Documents/Codex/2026-11-08/given-the-recent-security-fuckup-of/linux
```

The runner extracts the unmodified `ext4_sync_file` body from the pinned Git
blob, compiles it with controlled helper responses, and compares its ordered
helper calls and return value with the Haskell interpretation. On 2026-11-08,
all 25,000 supplied environments agreed: five representative return values
(0, EIO, ENOSPC, EROFS, ENOMEM) at five boundaries, and three Boolean inputs.
Trace hooks and the lock assertion are disabled; the assertion is assumed to
hold. Calls, their effects, concurrency, and the feasibility of response
combinations are not validated by this check. Generated C, binaries and object
files go only to ignored `.generated/ext4-translation/`.

`models/operational/Errseq.hs` represents the shared 32-bit error word, the
observer cursor, and suspended read/compare-exchange/cursor-store steps from
the pinned `lib/errseq.c`. It uses Word32 arithmetic, including counter wrap,
and admits valid errno values 1..4095. It assumes serialized access to each
cursor and sequentially consistent interleavings of the represented operations;
it is not a Linux memory-model proof or a complete filesystem error model.
Its operations have a differential check against the pinned C implementation:
`uv run scripts/maintenance/check_errseq_translation.py KERNEL_CHECKOUT`.
The harness keeps all `lib/errseq.c` implementation text, replaces its includes
with controlled primitive definitions, and permits replacement of the shared
word immediately before the first compare/exchange. The checked cases agree
on shared word, cursor, and return for set/sample/check/advance, including
unseen-error coalescing, failed compare/exchange, writer retry and counter wrap.
This covers selected bit patterns and supplied interference, not all reachable
concurrent executions or weak-memory effects. Generated files stay in scratch.

From `models/operational/`, check with
`ghc --make -Wall -Werror -fno-code Errseq.hs ExploreErrseq.hs`, then run
`runghc ExploreErrseq.hs`. The checked witness has a reader retain EIO while
a concurrent writer replaces the shared word with ENOSPC; the reader's failed
compare/exchange leaves ENOSPC pending for its next observation. A separate
unobserved EIO-then-ENOSPC sequence reports only ENOSPC. Both witnesses ran with
GHC 9.14.1. Invalid errno warning behavior and set's invalid-input debug return
are excluded by the constructor; shared-word effects for valid inputs follow
the inspected source. Public sample/check functions are single-read operations.

Run SANY/TLC from the model's own directory so imports and module names resolve.
For example, from `models/writeback/`, with the locally installed checker:

```powershell
java -cp C:/Users/carte/Downloads/tla2tools-1.7.4.jar tla2sany.SANY CacheAfterFailure.tla
java -XX:+UseParallelGC -cp C:/Users/carte/Downloads/tla2tools-1.7.4.jar tlc2.TLC -metadir ../../.generated/writeback -workers 1 -config CacheAfterFailure.cfg CacheAfterFailure.tla
```

The `Refute` configurations intentionally search for counterexamples;
`CacheAfterFailureRepair.cfg` searches for a reachable repair trace by refuting
its absence. An invariant violation in those runs is the requested witness.

## Artifact policy

Version source, configurations, substantive findings, and machine-specific
input captures. Do not retain outputs reproducible by deterministic or
stochastic reruns: checker working files, checker/guest logs, caches, or
duplicate source/output ZIPs. Put generated scratch in
`.generated/`; it is ignored. Historical versions remain in Git.

External Linux/xfstests clones and QEMU/kernel tooling remain under
`C:/Users/carte/Documents/Codex/2026-11-08/given-the-recent-security-fuckup-of`.
The guest launcher requires that dependency root explicitly. Historical notes
and the archived checkpoint may mention the former `verification/` layout.
