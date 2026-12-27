# Shared memory (SHM)

A block's reference count is the number of holders that may still read it.

### SHM-1 The allocator is a block's first holder
Status: implemented
Checked by: threads_allocating_together_never_share_a_block

An allocation returns a block with one reference, held by the caller.

### SHM-2 No two holders are handed the same free block
Status: implemented
Checked by: processes_allocating_together_never_share_a_block, threads_allocating_together_never_share_a_block, a_child_forked_mid_allocation_can_allocate

A block is claimed under its volume's lock, by moving its count from zero
to one; the scan that finds it and the claim are one critical section. A
large volume's only block is claimed by the exchange alone (SHM-18).

### SHM-3 A sender hands the recipient its own reference
Status: implemented
Checked by: a_donated_reference_survives_the_sender_release, tla:ShmHandoff, tla:ShmHandoff_receiver_takes_reference.bug

A block named in a packet that leaves the process carries a reference the
sender took on the recipient's behalf before sending. The recipient
inherits it and never takes its own on arrival: there is always a window
before an arrival-side increment in which the sender may release.

### SHM-4 A reference is released once, by its holder
Status: implemented
Checked by: incref_refuses_a_free_block, incref_refuses_a_block_whose_last_reference_is_dropping, golden:failed-read-frees-block, tla:ShmHandoff

Taking a reference on a free block, or on one whose last reference is
being dropped, fails instead of reviving it.

### SHM-5 A holder's death does not stop allocation
Status: implemented
Checked by: a_volume_whose_lock_holder_died_does_not_stop_allocation, a_dead_holder_poisons_the_lock

A process that dies holding a volume's lock leaves that volume's block
list possibly half edited. The volume is never allocated from again; the
allocator moves to another volume or grows a new one.

### SHM-6 A released block is scrubbed before it can be reused
Status: implemented
Checked by: a_released_block_reads_as_poison_and_a_new_one_as_zero, a_large_released_block_is_scrubbed_throughout, coalescing_invalidates_the_absorbed_block_header, every_process_poisons_as_the_program_does

The last release fills the block (zeros, or a marker byte under
`MORLOC_SHM_POISON=1`) and only then publishes it as free, with release
ordering; the allocator reads that state with acquire ordering. On x86-64
a block of 8 MiB or more is filled with streaming stores, which bypass
the cache and are not ordered by a release store, so a store fence ends
the fill before the publish. When free
blocks merge, the absorbed block's header is zeroed too, as is a remainder
too small to carry a header, so a free block reads as zero throughout and
a stale pointer to an absorbed block fails every header check. Whether
to poison is the program's choice, not each process's: the primary
volume's creator records its setting in the volume header and every
process that maps the volume follows it.

### SHM-7 Arguments and results are owned separately, even when one block
Status: implemented
Checked by: a_holders_release_leaves_the_arenas_reference, an_arena_releases_cached_sub_packets_its_eval_left, a_cache_hit_leaves_the_arena_entry_of_its_miss, a_replys_reference_is_released_with_its_guard, tla:ArenaRefs, tla:ArenaRefs_acquired_shfree.bug, tla:ArenaRefs_struct_forgets.bug

A result that aliases an argument has two holders and two references. On
a thread with an eval arena, the arena holds the reference of each block
allocated there and of each block a holder that held it alone gives it
(SHM-14). A reference anything else takes on a block -- a stream's cache,
a cache hit the eval reads, an Arrow view, the daemon's copy of a
pool's reply -- belongs to its holder, which releases it without touching
the arena.

### SHM-8 A dead holder's references are recoverable
Status: implemented
Checked by: a_worker_that_ends_unretired_ends_the_pool, a_retiring_worker_leaves_the_pool_running, a_process_counts_the_references_it_holds, a_donated_reference_leaves_the_senders_count_and_joins_the_receivers, a_revoked_donation_returns_to_the_senders_count, a_closed_output_stream_leaves_no_reference_counted_to_its_process, a_settled_channel_leaves_no_reference_counted_to_its_process, an_open_output_stream_does_not_keep_its_opener_from_retiring, tla:WorkerExit, tla:WorkerExit_status_inferred.bug, tla:WorkerExit_retire_holding.bug, tla:WorkerExit_no_recovery.bug, tla:WorkerExit_flag_before_reap.bug

A block's count is shared by all its holders and names none of them, so a
dead holder's references are recovered by discarding the namespace, never
one by one. Each process counts the references it holds: allocating or
taking a reference adds one and releasing removes one, a donated reference
leaves the sender's count when donated and joins the receiver's when its
reply arrives, a reference a stream registry slot or channel queue holds
belongs to no process, a block another process allocated for this one (a
stdin batch from the nexus) is counted when it is released, and a forked
child starts at zero. A worker of a
fork pool (Python, R; NET-9) ends in one of two ways. It retires, which it
does only when idle and only if its language lets workers retire (Python:
after a garbage collection and its tracker flush), with its count at zero,
after writing its pid to the coordinator; or it ends any other way, by a
signal, an error, or an exit of any status without that token, and the
coordinator then ends the pool.
The exception is shutdown: it signals the pool's whole process group, so
the coordinator's shutdown flag is set before any worker can exit of it,
and a coordinator that finds its flag set after reaping a worker ends
normally rather than as failed; the namespace is discarded either way.
R workers never retire. When a pool ends, a daemon or MCP nexus runs its
coordinated recovery (DAEMON-1), which discards the whole namespace, and a
CLI run fails. A worker crash therefore restarts every pool of a daemon,
and a client that repeatedly crashes a worker reaches the recovery loop
guard, which stops the daemon. References held by children forked from user
code are not covered. Model: `tla/WorkerExit.tla`.

### SHM-9 A lock released by an unwinding panic marks what it protects as damaged
Status: implemented
Checked by: a_process_that_panics_inside_the_lock_poisons_it, a_thread_that_panics_inside_the_lock_poisons_it, a_thread_that_lives_on_after_a_caught_panic_does_not_wedge_the_lock, a_lock_taken_while_already_unwinding_is_released_normally, a_panic_caught_inside_a_section_entered_while_unwinding_poisons_the_lock, a_panic_inside_a_stream_poisons_it, tla:PanicExit, tla:PanicExit_unlock_on_unwind.bug

The volume lock is robust so that a holder's death inside the critical
section reaches other processes as a dead owner, which poisons the volume.
A section left any other way than by completing it -- a panic unwinding
through it, or an error return that means the block list is inconsistent --
must reach them the same way, never as a normal unlock. The section ends
by releasing its guard explicitly; a guard dropped without that marks the
lock poisoned and then unlocks, so every later taker, in any process or
thread, skips the volume. The lock is never left held by a live thread,
which a thread that catches the panic and goes on would otherwise keep
forever. A section that a destructor enters and completes during an unwind
releases normally; a panic inside it poisons, whatever the thread was doing
before. The stream slot lock is a recoverable lock whose only user, the
slot guard, marks its slot poisoned whenever it is dropped during an unwind
and then releases it.

### SHM-10 A release, a new reference and a pointer conversion take no process lock
Status: implemented
Checked by: a_release_a_new_reference_and_a_conversion_take_no_process_lock

They find a pointer's volume in a list of published volumes that grows
while the process runs and is emptied only by a recovery that has stopped
every thread that could read it (DAEMON-1), so no volume is unmapped under
them. A release's scrub then runs outside every lock.

### SHM-11 An allocation waits on another process only while holding no process lock
Status: implemented
Checked by: an_allocation_waits_on_no_process_lock, tla:AllocWait, tla:AllocWait_alloc_mutex.bug, tla:AllocWait_grow_under_volumes.bug, tla:AllocWait_uncounted_reader.bug, tla:AllocWait_loser_unlinks.bug

An allocation reads the published volumes (SHM-10) and waits for each
volume's own lock holding nothing else. When none has room, one thread of
the process grows at a time, under a lock that is fresh in a forked child:
it looks again, builds the new volume outside every other lock, and
publishes it under VOLUMES. A process that picks an index another process
took opens that volume instead and never removes its name.

### SHM-12 A process grows the program's memory only when no volume has room
Status: implemented
Checked by: a_process_out_of_room_uses_a_volume_another_made, a_volume_that_cannot_be_initialised_leaves_no_name, discarding_a_file_segment_leaves_the_object_of_its_name, a_new_volume_is_sized_to_the_request_beyond_the_growth_step, volumes_grow_in_number_slower_than_the_memory_they_hold, a_volume_mapped_twice_keeps_its_first_mapping, tla:NamespaceGrow, tla:NamespaceGrow_no_lock.bug, tla:NamespaceGrow_no_remap.bug, tla:NamespaceGrow_map_uninit.bug, tla:NamespaceGrow_bump_after_init.bug

Volumes are numbered in order; the primary volume's header holds the next
number and a growth lock that reports a holder's death rather than
disabling itself. A process out of room maps every initialised volume
numbered below the next number and looks again; then it takes the growth
lock, maps and looks once more, and only then creates the next volume,
exclusively, counting it once the create succeeds. The new volume holds
the request; beyond that it is twice the largest volume, but no more than
the largest of the request, 64 MiB and a quarter of all volumes' size. So
a new volume beyond the request costs at most a quarter of the memory the
program already holds, rather than twice its largest volume, and the
number of volumes still grows with the logarithm of that memory. A name that already exists was made by a creator that
died before counting it: it is used if initialised and skipped otherwise,
and never removed; a creator that cannot initialise the volume it made
removes it. The growth lock is taken after the process's own growth
lock (SHM-11) and before any volume's lock. Mapping a volume this process
already maps keeps the first mapping.


### SHM-13 A reference names the allocation it was made for
Status: implemented
Checked by: a_packet_naming_a_reused_block_is_refused_every_time, a_packet_naming_a_released_block_is_refused_every_time, bindings_resolve_received_references_only_through_the_check, only_the_check_and_the_builder_touch_a_packets_generation, a_stale_reply_is_refused_when_inherited, a_tracked_release_finds_only_a_live_block, no_reference_packet_is_built_for_an_interior_address, an_unstamped_reference_packet_is_refused, a_block_reads_as_held_only_while_a_holder_holds_it, a_packet_for_a_live_block_is_read, a_reclaimed_address_gets_a_new_generation, a_claim_that_finds_its_block_in_use_changes_nothing, tla:ShmClaim, tla:ShmClaim_bump_then_cas.bug, tla:ShmClaim_cas_then_bump.bug

Every block carries a 16-bit generation beside its size. Claiming a block
for an allocation advances it (skipping 0), a block split off another
starts at the parent's, and a merge keeps the larger of the two, so a
header made again at an address starts past every allocation it held
before. A claim moves the count from 0 to the mark a release uses before
it splits the block, then advances the generation and stores 1, so a
claim that finds its block in use changes nothing, and a check that reads
a count of 1 reads the new generation (tla:ShmClaim checks this order of a claim against a check). A new header's
other fields are stored before its magic word, with release and acquire
ordering on the magic. A reference packet records the generation of the block it names
when it is built, and none is built for an address no held block begins at; a
packet recording 0 is refused. The runtime reads a received
reference only through the check that a block still begins there, is
held, and has that generation (a released block may keep its generation
until it is claimed again); the check reads the count before the
generation, so a claim it observes has already advanced the generation.
Otherwise the read fails. The packet is not written to: every later read
or adoption through it is refused the same way, and a release through it
releases nothing, so none reaches the block's new owner; a pool's late
release of a packet whose block its tracker already gave back is not
reported. Every runtime reader, the daemon and each
binding's release and adoption resolve a received reference only through
this check; a reply that fails it is an error of the call that received
it. The check detects a reference used after its allocation ended (a
protocol slip); it does not prevent one: once a slip has happened, each
later check of the stale packet can match a generation that came round
again (one in 65535 per check at a busy address). Relptrs nested inside
values are not checked.

### SHM-14 An arena releases only references it alone holds
Status: implemented
Checked by: an_arena_conserves_the_references_it_records, recording_a_block_twice_is_refused, keeping_a_shared_block_is_reported, a_block_released_behind_its_entry_is_not_released_again, a_taken_value_is_kept_by_the_arena, a_rollback_after_compaction_releases_what_followed_its_checkpoint, a_free_before_the_checkpoint_keeps_later_entries_in_the_rollback, files_go_at_the_rollback_after_them_and_at_the_end, a_rollback_discards_the_streams_opened_after_its_checkpoint, reading_a_stream_inside_an_arena_leaves_no_block, tla:ArenaRefs, tla:ArenaRefs_hit_recorded.bug, tla:ArenaRefs_hit_recorded_swap.bug, tla:ArenaRefs_handoff_keeps_entry.bug, tla:ArenaRefs_length_checkpoint.bug

An eval arena holds at most one entry per block, standing for the one
reference the arena holds on it. The entry is made when the block is
allocated on the arena's thread, or when a holder that held the block
alone gives the arena its reference (a block decoded ahead of a stream
read, a value the eval keeps from a read or a load). Freeing the block
through its holder, or handing it to a structure, takes the entry.
Recording a block that already has an entry, or giving the arena a block
another holder keeps, is reported: the first means its earlier reference
was released without the arena. Entries keep the order they
were recorded in, so a checkpoint is the number of entries recorded, and
a rollback releases exactly the entries recorded after it, with the
temporary files and streams recorded after it; the arena's end releases
the rest. The arena releases a block only while it still has the
generation it was recorded with (SHM-13) and a reference left. Under
these rules an arena never releases a reference that a handle or
structure holds, and nothing it recorded outlives it.

### SHM-15 An argument sent by reference lies in the block it names
Status: implemented
Checked by: an_argument_sent_by_reference_is_one_block, an_argument_is_copied_only_when_it_spans_several_blocks, only_a_value_in_one_block_lies_within_it

An argument the nexus or the daemon sends to a pool in a packet that
names a block lies wholly inside that block, so the pool holds the whole
value with the one reference it is handed (SHM-3), however long it keeps
it (a Python pool's numpy views of an argument). Arguments read from text
are read into one block; one built from several values (a record unrolled
from flags, an `@many` list) that does not lie in its root's block is
copied into one before it is sent. A table below the root counts as
another block, which such a copy refuses.

### SHM-16 A pool that releases by collection collects before received tables pile up
Status: implemented
Checked by: golden:arrow-chunk-stream

A pool whose language drops a received block only when its collector
finalizes the value that holds it (R) runs its collector when the table
views it holds exceed a budget (MORLOC_R_GC_BUDGET_BYTES bytes, 32 MiB by
default, 0 for never), checked as each request arrives and as each table
is received, so a loop over received tables inside one request holds a
bounded number of them. Within one request, after a collection the next
one waits until the views exceed twice what it left live, or the budget if
that is larger, so values the program keeps do not cost a collection on
every table; each request starts again from the budget. What the collector
frees is only what no value still reads (SHM-4).

### SHM-17 Running out of shared memory ends every pool
Status: implemented
Checked by: a_pool_that_runs_out_of_shared_memory_exits_with_its_own_status, outside_a_pool_running_out_is_an_ordinary_error, a_pool_failure_that_is_not_lack_of_space_is_an_ordinary_error, a_defect_reading_a_made_volume_that_cannot_be_mapped_ends_every_pool, a_failed_release_never_ends_the_pool

When the allocator fails in a pool process, after releasing what gone
children still leased (FORK-15), the process writes the size it asked for
and the reason to stderr and exits with status 71, without unwinding: no
`@try`, catch-all or binding sees the failure. A job spans pools and any of
them may hold the memory, so every pool ends and every volume goes: a
one-shot run fails with 1 (LIFE-3), and its teardown ends the other pools
and removes the volumes; a daemon runs the recovery it runs for any pool
death, which ends every pool, removes the namespace and starts it anew. In
the nexus or a daemon process itself the failure is an error of its
request or run. A pool that cannot map a volume that was made, to read a
value in it, has lost shared memory the same way and exits 71 (PANIC-14).
Only lack of space counts as running out: the file system behind the
volumes refusing a volume (after a volume of the exact size was tried) or
the volume table being full. A request larger than that file system, and
every other allocator failure, is an ordinary error everywhere.

### SHM-18 A large request gets a volume of its own, emptied when freed
Status: implemented
Checked by: a_large_request_takes_a_volume_of_its_own, a_large_block_is_found_only_at_its_start_and_read_only_within_it, a_released_large_block_reads_as_zero_kept_or_removed, large_requests_past_a_small_tmpfs_fall_back_cleanly, tla:LargeVolume, tla:LargeVolume_no_cas.bug, tla:LargeVolume_publish_before_commit.bug, tla:LargeVolume_failed_commit_keeps_pages.bug, tla:LargeVolume_punch_header_page.bug, tla:LargeVolume_interior_header_read.bug

On Linux tmpfs, where populating a mapping fails with an error rather
than a signal, a request of at least the large bound gets a one-block
volume: its data starts page-aligned after a header that ends the first
page, the volume is created sparse at the request rounded up to a power
of two, and its memory is committed only for the request, outside every
lock, after the block is reserved by moving its count from 0 to the mark
a release uses (SHM-13). A commit that fails gives back every page it
took, frees the block and falls to the general path, which owns the
fallback directory and running out (SHM-17). General volumes neither
serve nor size themselves by large ones. In a large volume the SHM-13
check accepts only the block's own offset, without reading memory at any
other, and a read through a relptr nested in the value is bounded by the
block's committed bytes (the volume is published with no size, so every
resolve into it, from any language, takes the runtime's resolve, which
reads that bound). A large block is
claimed by the exchange alone: it is the volume's only block, so no lock
guards a list. Releasing a large block scrubs it and keeps it committed while
the committed bytes of free large volumes stay within a budget, and
otherwise removes its pages, which then read as zero (SHM-6); the budget
is counted over the large volumes a process maps. A refused removal is
followed by the fill. Under poison a release fills its block with the
poison byte and keeps it; pages kept so are given back only when room
runs short, and then read as zero. A process that
dies while its large block is reserved leaves the volume reserved, with
its pages, until the namespace is discarded (SHM-8, DAEMON-1). Elsewhere
(macOS, older kernels, the fallback directory) every request takes the
general path. The test of falling back past a small tmpfs needs a
private tmpfs and runs by hand.

### SHM-19 A free of a block its caller does not hold ends every pool
Status: implemented
Checked by: a_free_of_a_block_already_free_ends_the_process

A release that finds no block at its address, or a block that is already
free or being released, means a holder released a reference it did not
hold, which only a defect in the runtime or a binding can do. The process
writes the address and the reason to stderr and exits with status 71
without unwinding, as when shared memory runs out (SHM-17): in a pool
every pool ends and every volume goes, a daemon recovers as from any pool
death, and in the nexus the run fails and its volumes are swept by the
next run (DAEMON-13). A second release that lands after the block was
claimed again cannot be seen this way: it releases its new holder's
reference.
