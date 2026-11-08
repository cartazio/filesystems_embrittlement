# Compaction checkpoint — 2026-11-08
Author: Carter Schonwald

## Live intent

Carter: characterize actual semantics and differences of Btrfs, ext4, XFS, including failures and retries. Model what they do. Eventually do useful work with that model and understanding. Goal reactivated by Carter; no outstanding contract-design question. Kernel reliability audit and filesystem upgrades remain motivations, alongside enjoyable science, stable fast storage, and user-data backups/snapshots.

Canonical agent.md, design-standard.md, coding-prefs.md, registry.toml and canonical entity-reasoning, critically-read-documents, handoff-docs-are-operational-not-authoritative skills reloaded this turn. SSH Git, native Windows, no WSL/worktrees/subagents. Preserve local .agent state. Notify skill for UAC attention. Scripts need static checks before execution. Do not restate preceding turns reflexively.

## Locations and operational state

Research: C:/Users/carte/Documents/filesystems_embrittlement, branch research, latest existing commit 802fc87, clean at checkpoint start. Sources/models/logs in verification/. Main accumulated findings: verification/NVMeFindings.txt. A new Sublime Text window was opened using subl.exe --new-window on this research folder; process title observed: untitled • (filesystems_embrittlement) - Sublime Text.

External dependency root: C:/Users/carte/Documents/Codex/2026-11-08/given-the-recent-security-fuckup-of. linux HEAD fa4ad798f6f681031775266044ba1b0cf3c670bd; xfstests HEAD 22348afe338c0f6d540c0d7ef0db749eaa51b218 (revision claims carried from earlier source work; verify before new comparisons). Full native SSH clones. Linux sparse checkout has known Windows case-collision dirt; preserve it. Tools, tools-downloads and .venv-verification also remain here. Research copy of guest launcher has not been relocated operationally.

QEMU WHPX guest was established earlier, Alpine 6.18.60, RAM root, no host disks, serial TCP4445. Unified exec session19545 may be stale: recheck before use, no running claim. Guest installed btrfs-progs, xfsprogs-extra, e2fsprogs, device-mapper and util-linux. No completed runtime crash test. Earlier TCG test lacked xfs_io. Do not resurrect fixed generic790 merely to test tools.

## Research continuation pointers (earlier observations, recheck code before extending)

Shared errseq: mapping error state vs per-struct-file cursor. dup shares struct file; independent open samples error sequence. Repeated errors can coalesce, latest errno replaces earlier. New open after unseen error differs from new open after an observer marked it seen. Notification consumption is distinct from repairing failed writes. lib/errseq.c, lib/tests/errseq_kunit.c, mm/filemap.c, fs/open.c, fs/file.c. KUnit source read, not executed.

Btrfs: fs/btrfs/file.c btrfs_sync_file uses whole-file range; ordered extent completion, tree log publication and full-transaction fallback have separate state. ordered-data.c get_ordered_extents_for_logging/remove_ordered_extent; tree-log.c attaches pending ordered extents; transaction.c waits counter. A counter reaching zero does not mean success. inode.c btrfs_finish_one_ordered cleans up failed ordered extents, marks errors and removes ordered extent even on failure. Need finish tracing actual cache retention/redirty/read semantics rather than importing historical paper behavior into current HEAD.

ext4 fs/ext4/fsync.c read: emergency-state check; file_write_and_wait_range; no-journal metadata/parent sync or journal fast/full commit; conditional block-device flush; final file_check_and_advance_wb_err. fs/ext4/page-io.c ext4_end_bio sets EXT4_IO_END_FAILED and mapping error; finish/deferred completion and unwritten-conversion handling are next source targets. Do not equate redirty of skipped/unsubmitted buffers with retry of failed device I/O.

XFS fs/xfs/xfs_file.c xfs_file_fsync read: file_write_and_wait_range, shutdown check, log force inode, device flush if log not flushed. Read path checks shutdown too. Next trace XFS ioend/completion and iomap writeback error handling, including unwritten and overwrite differences. Partial fs/iomap/buffered-io.c read does not settle retention.

Existing FlushProtocol.tla is a small successful-I/O abstraction: data completion precedes flush, completed vs stable separate, PREFLUSH/FUA variants; lacks I/O failures, metadata handoff and recovery-root selection. Prior both-barriers pass13states, other variants fail. NamespaceLog/LogCoverage/LogPublication and Lean lemma also archived; no kernel refinement proof claimed. Do not spend another turn rerunning unchanged toy checks.

xfstests generic441/fsync-err.c expects failed fsync followed by successful retry even before healing; btrfs146 uses full helper. Helper rewrites same bytes, does not read back, hence not evidence of content repair. generic487 concerns new observer; btrfs172/206 structural replay; btrfs209 digest test includes explicit commit. dm-log-writes ignores completion error status in normal_end_io: error-injected replay needs status provenance.

Earlier selected readings: Ferrite ASPLOS2016 sections4/5.1; Rebello CuttleFS TOS2021 sections3.3.3/4/7.2. Neither whole paper read. Historical Btrfs rollback and ext4/XFS cached bytes are hypotheses to reassess at pinned HEAD, not current measurements.

NVMe Identify captures are versioned; 990PRO4TB vs980PRO2TB remain distinct. Both power-fail atomic unit512B; no Streams/FDP advertised. Windows queue query failed; published/model-specific allocation counts are not hardware maxima. Flush orders previously completed writes across queues, not arbitrary outstanding writes. No physical power-loss experiment claimed.

## Next concrete work

1. Complete data-write failure completion traces for each filesystem at the pinned revision, recording configuration distinctions and unresolved edges.
2. Implement a small comparative transition model from those traces: bytes/cache/dirty/writeback state, mappings and durable metadata, observer cursors, availability, faults, retry/rewrite/reopen/dup, crash/recovery. Keep observed behavior separate from unknown transitions.
3. Ask the checker for short distinguishing traces and counterexamples to specific application recovery assumptions; translate useful traces into guest experiments with distinct payload generations and readback before/after crash.
4. Reconcile observed traces with the model; use the resulting understanding to evaluate application protocols and possible filesystem improvements. No requirement to choose an ideal promise first.
