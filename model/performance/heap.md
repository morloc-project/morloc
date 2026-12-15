# Pool heap policy (HEAP)

What a pool's allocator policy (LIFE-7) costs and saves, for the
allocation patterns pools meet. Each item is measured under three
policies, interleaved in one run: `adaptive` (the default: the preset at
start, `malloc_trim(0)` after `MORLOC_HEAP_TRIM_IDLE_MS` of quiet),
`static` (`MORLOC_HEAP_TRIM_IDLE_MS=0`: the preset, never trimmed) and
`glibc` (`MORLOC_MALLOC_TUNING=off`: glibc's own adaptive thresholds). The
preset is mmap threshold 32 MiB, trim threshold and top pad 64 MiB; a
fork-pool worker uses `MORLOC_FORK_HEAP_PAD_BYTES` (16 MiB) for both. In
the cited run `static` also left a fork-pool worker's mmap threshold
unset, as pools did before LIFE-7, so its `py` rows show that earlier
policy.

A pool reports its own time, minor faults and memory (`ms`, `flt`, `hwm`,
`held`): pools are not waited-for children of the harness. `ms` is time
inside the pool for the work alone, except for HEAP-1, where it is the
wall time of the run. Sizes are in the parameter names.

### HEAP-1 Pulling a stream costs the same under every policy
Intent: proposed
Bench: heap
Model: t = c + b * B; B bytes pulled with `@next` (256 MiB of I64), by batch size
Measured: results/2026-12-15-0533-164b026c9+dirty-heap-policy: rs 1 MiB batches: adaptive 70 ms, static 69 ms, glibc 75 ms (6520 against 8574 faults); cpp 1 MiB: 69, 71, 74 ms; py 1 MiB: 1096, 1196, 1117 ms
Limit: drain.rs.adaptive.1024.ms <= 80 ms, drain.cpp.adaptive.1024.ms <= 80 ms

The re-faulting that motivated the preset no longer shows on a uniform
stream: glibc costs 5 to 8% more in Rust and C++. In a Python worker the
`static` preset (no mmap threshold) is 9% slower than `adaptive`.

### HEAP-2 A buffer made and dropped repeatedly is served from the heap
Intent: proposed
Bench: heap
Model: 1 GiB of buffers of one size, made, filled and dropped
Measured: results/2026-12-15-0533-164b026c9+dirty-heap-policy: rs 16 MiB: adaptive 60.2 ms, static 62.8 ms, glibc 68.7 ms (4096 against 8193 faults); 64 MiB: about 585 ms in all three (262160 faults: every buffer is mapped)

glibc's adaptive threshold reaches a fixed size after one round; the preset
saves that round. A buffer over 32 MiB is mapped and faulted every time
under every policy.

### HEAP-3 A buffer grown in steps
Intent: ruled 2026-12-15
Bench: heap
Model: one buffer grown to n MiB, 4 KiB at a time
Measured: results/2026-12-15-0533-164b026c9+dirty-heap-policy: rs 128 MiB: adaptive 111 ms, static 110 ms, glibc 74.8 ms; rs 32 MiB: 22.9, 22.9, 17.1 ms; py 32 MiB: 33.8, 25.3, 18.5 ms; cpp 128 MiB: 148 ms in all three

The preset's cost. Below the mmap threshold a growing block lives on the
heap, so growth copies instead of remapping, and the copies stay resident
(`hwm` 167 against 135 MiB at 128 MiB in Rust). C++ `std::string` copies on
growth whatever the policy. This cost is accepted: glibc's defaults serve
this case better but cost 1.6 to 5.5 times more on buffers of varying size
(HEAP-5). The preset stays until a setting does at least as well as glibc's
defaults in every case.

### HEAP-4 A pool gives back what it no longer holds once quiet
Intent: proposed
Bench: heap
Model: held = resident memory 1.5 s after a peak of n MiB is dropped
Measured: results/2026-12-15-0533-164b026c9+dirty-heap-policy: rs 1024 MiB: adaptive 24 MiB, static 1032 MiB, glibc 8 MiB; cpp 1024 MiB: 26, 1034, 10 MiB
Limit: peak.rs.adaptive.1024.held <= 64 MiB, peak.cpp.adaptive.1024.held <= 64 MiB

Under `static` a pool keeps its peak until it exits.

### HEAP-5 Buffers of varying sizes are served from the heap
Intent: proposed
Bench: heap
Model: rounds of 64 buffers of 1 KiB to k KiB, sizes varying, made, filled and dropped
Measured: results/2026-12-15-0533-164b026c9+dirty-heap-policy: rs 4 MiB: adaptive 286 ms, static 290 ms, glibc 469 ms (39212 against 137285 faults); cpp 1 MiB: 197, 199, 1082 ms (9514 against 520386 faults); cpp 16 MiB: 412, 422, 836 ms
Limit: mixed.rs.adaptive.4096.ms <= 350 ms, mixed.cpp.adaptive.4096.ms <= 350 ms

The case the preset exists for: batches of varying size. glibc's threshold
chases the sizes and its trims return pages the next round faults in
again; it is 1.6 to 5.5 times slower.

### HEAP-6 A trim costs the next call its faults
Intent: proposed
Bench: heap
Model: eight calls of 16 mixed rounds (k = 4 MiB) g ms apart; the last call's time
Measured: results/2026-12-15-0533-164b026c9+dirty-heap-policy: rs g=500: adaptive 230 ms, static 215 ms; g=1500: adaptive 272 ms (32740 faults), static 219 ms (0), glibc 269 ms; cpp g=1500: 279, 217, 282 ms

The price of HEAP-4: a call that follows a quiet spell longer than
`MORLOC_HEAP_TRIM_IDLE_MS` faults back in what the trim returned, about
25% here, as glibc does on every call. Calls closer together pay nothing.
