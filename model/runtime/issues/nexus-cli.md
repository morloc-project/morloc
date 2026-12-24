# Nexus command-line parsing

- **A `view --pattern` group cannot hold a group.** [reproduced, 0.109.0]
  `.(.0;(.1;.0))` does not parse; no item says whether a group may hold a
  group.

- **UNSOUND: `@form list` loads a header row as data.** [reproduced,
  0.109.0] Spec gap: no rule tells a header from a row. `record Gene =
  Gene { name :: Str, chrom :: Str }`, `--' @form list [Gene] -> [Gene]`
  on `name,chrom\ntp53,chr17\n` returns two records, the first
  `{"name":"name","chrom":"chrom"}`; with the header `chrom,name` the
  values are bound in declaration order, so names and chromosomes swap
  with no error. A header is caught only when a name fails its column's
  type. Headed files now have `@form table` (CLI-13, CLI-14); `@form list`
  still has no rule that tells a header from a row.

- **Empty cell for an optional field is undefined.** [reproduced, 0.109.0]
  Spec gap: no rule for absent values in `@form list` rows. Record
  `{label :: Str, n :: ?Int}`: row `b,` is rejected, only `b,null` gives
  null. An empty `Str` cell gives `""`, so `?Str` empty is ambiguous.
  Needs a ruling.

- **`@form list` bool cells accept only `true`/`false`.** [reproduced,
  0.109.0] Spec gap: `True`, `TRUE`, `1` are rejected; whether table
  cells follow JSON spelling needs a ruling.

- **A typo in a directive name on a `@form table` argument only warns.**
  [read] Gap in CLI-13: Desugar.hs appends an unknown key to the
  description with a warning, so `@tabel.header none` is accepted and the
  header-required default applies. Only `@table.*` is reserved. Open:
  should every unknown key be an error on an argument with `@form table`?
- **A non-packet argument file is read by its extension.**
  [reproduced, 2026-10-21] Violates CLI-1. A file that is not a packet is
  dispatched by name before its bytes: cli.rs `load_morloc_data_file_from`
  (`ends_with(".json")`). `@load` shares the loader (INTR-3). Repro:
  /work/plans/model-audit-2026-10-21/repro/G/args/a1.loc.
- **`-f packet`/`-f voidstar` of a top-level null or `()` writes
  nothing.** [reproduced, 2026-10-21] Violates CLI-5. `nul x = Null`:
  `-f packet nul 1 | wc -c` is 0 (`--keep-null` restores it), so a downstream `-` reader cannot tell no value from a
  broken pipe. Deliberate in morloc-nexus dispatch.rs:1441-1445 and 1506-1510, to avoid a
  phantom packet after an `@stdout` stream. Either CLI-5 carves out
  streaming commands or the code narrows the condition. Repro:
  /work/plans/model-audit-2026-10-21/repro/G/out/o.loc.
- **Help formats a flag's default two ways.** [reproduced, 2026-10-21]
  `scan -h`: `-i` shows `type: Bool` then `default: false` on its own line;
  `-m` shows `type: Int [default: 0]`.

- **`-f voidstar` of a table writes a shared-memory reference.** [read,
  2026-10-29] `print_morloc_data_packet` (packet_ffi.rs) rewrites an
  RPTR+VOIDSTAR reply into a self-contained packet, but prints an
  RPTR+ARROW one, and a FILE-source one, unchanged; the file names memory
  or a temporary file gone after the run, and reading it back is refused.
  Needs the Arrow IPC bytes written in place of the reference.
  [reproduced 2026-11-02] `-f packet` of the same Table round-trips: three
  writers each keep their own list of forms they can write. With SHM
  disabled, `-f voidstar` of a large value writes a temporary file's path
  [read]. Briefs/B5-B6.md (N-3, N-5).

- **Output-path defects found reading dispatch.rs.** [read, 2026-10-29]
  - `run_pure_command` passes `is_arrow = false` whatever the return type
    (dispatch.rs:1976; `run_remote_command` derives it at :799).
    [reproduced 2026-11-02] A pool-free `idT t = t` over a Table fails in
    every output form ("Cannot render a Table to generic JSON"; "Arrow SHM
    header describes ranges outside the block").
  - `run_remote_command` neither checks nor frees the errmsg
    `morloc_packet_size` sets (dispatch.rs:657, :682); the same unchecked errmsgs at two more
    `morloc_packet_size` calls and one `abs2rel` in dispatch.rs [read].
- **Stream output can fail after writing part of a packet.** [read,
  2026-10-29] packet_ffi.rs `normalize_data_packet_to_fd` lets a FILE+ARROW
  or FILE+DATA packet onto the streaming path, whose file payload reader
  refuses anything but a voidstar file, after the header has been written to the fd.
  `estimate_payload_size` bounds a value by its one block's size; a value
  spread over several blocks can exceed it, and a compressed stream then
  fails "frame index exceeds reserved space" (speculative).
- **`view -o` empties its target before anything can fail.** [reproduced
  2026-11-02, data loss] `view t.packet -f json -o t.packet` emptied the
  input, and a failed `view -o` leaves an empty output file [reproduced,
  0.109.0]. view.rs:686 and :946 call process.rs
  `redirect_stdout_in_place` (`File::create`, :911). A command's `-o` is
  staged and renamed on success since 738a8b210 (SLOT-40).
- **The view pattern checker accepts what the walker refuses.**
  [reproduced 2026-11-02] `.[i]` and `.[i:j]` on a Str pass pattern.rs and
  fail in the walker; one function (`infer_chain_schema`) should decide.
- **Whether an `@open` error names the path depends on the entry point.**
  [reproduced 2026-11-02] Nexus IFile names it; nexus IStream gives a bare
  "IO error: No such file or directory".
- **Numeric MORLOC_* settings ignore or clamp bad values silently.** [read,
  2026-11-02] WRITE_BEHIND_DEPTH, WRITE_BUFFER_BYTES, IFILE_CACHE_BYTES,
  CHANNEL_DEPTH, REGISTRY_SLOT_COUNT, FRAME_WORKERS. Warn or refuse needs a
  ruling (existing code warns elsewhere).
- **A scalar enum argument given as a packet file is parsed as JSON.**
  [reproduced 2026-11-02] A `DNA` or `?DNA` argument from a `-f packet` file
  fails "JSON parse error: expected value at line 1 column 1", while a
  `[DNA]` argument reads the same kind of file as a packet (CLI-1, proposed).
  [reproduced 2026-11-14, 0.112.0] golden enum-pattern-match: `./nexus -f
  packet complement A > a.pk; ./nexus complement a.pk` fails the same way,
  so the scalar path does not reach cli.rs's packet-magic check (:2324).
- **The nexus IFile check sees only existence.** [read 2026-11-04]
  dispatch.rs `check_ifile_arg` (:836, `check_ifile_path` :911) walks every
  IFile an argument holds and
  refuses a missing path, a directory and `-`, but passes `/dev/stdin`,
  `/dev/fd/0`, a FIFO, an unreadable file and a file of another element
  type; those fail later, in the pool's open, which names the path but
  not the argument. `link_ifile_arg` links only a bare IFile, so a staged
  `[IFile a]` argument saves its paths unlinked.
- **`@check.path x` and `w` pass a dangling symlink.** [read 2026-11-28]
  Gap in arguments-and-output.md (`@check.path`). morloc-runtime-types
  path_check.rs `check_x` uses `Path::exists()` and `check_w` `access(W_OK)`, both of
  which follow links, so a dangling link counts as absent and passes as
  exclusive-create or creatable. Whether the later writer follows the link
  is not checked; `symlink_metadata` would close the x case.
- **`-f voidstar` output of a reference or file packet names state outside
  the process.** [read 2026-11-29] Gap in arguments-and-output.md (output
  formats). packet_ffi.rs `write_data_packet` inlines only an RPTR+VOIDSTAR
  packet; an RPTR packet of another format (ARROW) and a FILE packet are
  written unchanged, so the output holds a relptr or a temp path that means
  nothing once the run ends. `normalized_packet` inlines both.
- **Some C entry points write `*errmsg` without a null check.** [read
  2026-11-29] Gap: morloc.h's ERRMSG convention does not say whether a null
  errmsg is allowed; `set_errmsg` accepts one. cache.rs `hash_morloc_packet`
  (`*errmsg = err`, ~871) and many other cache.rs sites (`*errmsg = err`),
  and packet_ffi.rs `return_ping` (`(*errmsg).is_null()`, ~150) dereference
  it unchecked.

- **A `key` pattern on a value that is no record crashes the nexus.**
  [reproduced, 2026-12-04, installed 0.116.0] Spec gap: no item says
  what the nexus does with a manifest pattern that does not fit its data.
  A pool-less program whose manifest applies a `key a` pattern to an
  `?Int` argument (built from `f :: ?Int -> Int; f x = (\r -> .a r) x`,
  which the type checker now refuses) exits 139 (SIGSEGV) on `./prog 5`
  and `./prog null`. No typed program reaches this now; the nexus should
  still refuse a pattern that does not fit rather than read past it.


- **A `Str` argument file ending in a lone CR loses it.** [read 2026-12-07]
  cli.rs ~2114-2115 strips one trailing `\n`, then one trailing `\r`
  whether or not a `\n` was stripped, so a file whose content ends in `\r`
  (no newline) reaches the command one byte short. Only a `\r` directly
  before a stripped `\n` should go. Spec gap: CLI-1 does not state the
  trailing-newline rule for raw `Str` file content.
- **A bare `-` reads stdin even where `-` is a legal value.** [read
  2026-12-07] cli.rs `classify_arg_source` (~150-158) returns Stdin for
  `-` or `/dev/stdin` before anything else, for every argument without
  `@source`, so `./prog echo -` meant as the one-character `Str` "-" reads
  standard input instead. The terminal guard (parse_arg.rs ~126) stops an
  interactive hang, but an open non-terminal stdin (ssh without -n, a
  supervisor, a pipe never closed) blocks forever. Likewise a token naming
  an existing file is read as that file. User ruling (2026-12-07): stdin
  must never substitute for `-` where `-` can be a value. Spec gap: CLI-1
  and CLI-3 do not say when a bare `-` is stdin; needs a ruling on whether
  bare `-` stays the stdin shorthand outside `@stdin`/`@source file`.
- **Help and usage errors leave the run directory behind.** [reproduced
  2026-12-23, 0.117.0] `./prog -h`, `-hh`, `./prog cmd -h` and `./prog
  --version` (refused, exit 2) each leave `/tmp/morloc.XXXXXX`, holding
  `.owner`, `temps` and the stdio socket, until a later run's startup sweep.
  In a container without /proc the owner record is `<pid> 0 ? ?` and the
  directory was still there after six later runs. main.rs makes the run
  directory (`init_shm`) before `phase2::parse_run` parses the command, and
  phase2.rs leaves by `e.exit()` and `std::process::exit(2)` (:151, :153,
  :253) without `clean_exit`. Fix direction: parse before making the
  directory, which also makes help cheaper; or leave through `clean_exit`.
  Spec gap: LIFE-4 does not say when the directory is removed.
- **An interrupt during a normal exit skips the cleanup.** [read 2026-12-24]
  `teardown` sets `CLEANING_UP` first (process.rs :873), and
  `signal_exit_handler` (:488) runs `stop_everything` only when it is the one
  to set it. So a first SIGTERM or SIGINT while teardown finishes streams or
  syncs the output file leaves by `_exit` with the pools running, and the run
  directory and the temporary file beside `-o` in place. Spec gap: DAEMON-6
  and LIFE-4 do not say what an interrupt during teardown does.
- **A stack overflow in the nexus is not reported.** [read 2026-12-24] The
  crash handler (process.rs :672-679) is installed without `SA_ONSTACK`, so on
  an overflowed stack it cannot run: no message, and the run directory and
  shared memory are left to the next sweep. Spec gap: STATE-7 speaks of a
  pool worker's signal stack, not the nexus's.
- **The umask is 0 for a moment while other threads run.** [read 2026-12-24]
  `plan_write` (orchestrate.rs :311) reads the umask by setting it to 0 and
  back, so a file another thread creates in between is open to everyone.
  `/proc/self/status` gives it without a write; or read it at startup.
