MHOME := $${MORLOC_HOME:-$$HOME/.local/share/morloc}
NEXUS := $(MHOME)/bin/morloc-nexus

# Every guardrail on `morloc-nexus view`:
#   * Buffered-output size gate on stream input (`-f json` on stream).
#   * Stream -> data size gate (`-d` on stream).
#   * Binary-to-tty refusal (`-f voidstar` piped through a fake tty).
#   * CLI mutex / -f-vs-packet-flag / -p-on-non-packet errors.
#   * A failed view leaves its `-o` file untouched.
#   * A stdin sub-packet whose declared length is past the input, or
#     overflows, is refused without allocating it (exit 1).
# Each refusal is checked twice: bare (exit 1 + refusal message) and
# with `--force` (exit 0). Size thresholds are shrunk via
# `MORLOC_VIEW_MAX_BUFFER_BYTES` so a small stream trips the gate.

all:
	rm -f *.err
	: > obs.txt
	morloc make -o prog main.loc 2> build.err
	./prog mkStream stream.packet 2>> obs.err
	./prog mkData   data.packet   2>> obs.err

	for n in 1099511627776 18446744073709551592; do \
	  python3 -c 'import struct,sys; b=bytearray(open("stream.packet","rb").read()); off,=struct.unpack_from("<I",b,20); struct.pack_into("<Q",b,32+off+24,int(sys.argv[1])); open("lying.packet","wb").write(b)' $$n; \
	  printf 'lying length exit: ' >> obs.txt; \
	  $(NEXUS) view - -f jsonl < lying.packet > /dev/null 2>tmp.err; printf '%s\n' "$$?" >> obs.txt; \
	  grep -oE 'stdin ended inside a sub-packet body|sub-packet length overflows' tmp.err >> obs.txt; \
	done
	rm -f tmp.err lying.packet
	# === Size gate: -f json on stream (buffered path) ===
	printf 'size gate -f json exit: ' >> obs.txt
	MORLOC_VIEW_MAX_BUFFER_BYTES=8 $(NEXUS) view stream.packet -f json > /dev/null 2>tmp.err; \
	  printf '%s\n' "$$?" >> obs.txt
	printf 'size gate -f json msg: '  >> obs.txt
	grep -oE 'pass --force' tmp.err | head -n 1 >> obs.txt 2>> obs.err
	rm -f tmp.err
	# With --force it succeeds (exit 0). We do not diff the JSON body;
	# the exit code alone confirms the guardrail lifted.
	printf 'size gate -f json --force exit: ' >> obs.txt
	MORLOC_VIEW_MAX_BUFFER_BYTES=8 $(NEXUS) view stream.packet -f json --force > /dev/null 2>>obs.err; \
	  printf '%s\n' "$$?" >> obs.txt

	# === Size gate: stream -> data ===
	printf 'size gate -d exit: ' >> obs.txt
	MORLOC_VIEW_MAX_BUFFER_BYTES=8 $(NEXUS) view stream.packet -d -o /tmp/g-s2d.packet 2>tmp.err; \
	  printf '%s\n' "$$?" >> obs.txt
	printf 'size gate -d msg: '  >> obs.txt
	grep -oE 'STREAM -> DATA' tmp.err | head -n 1 >> obs.txt 2>> obs.err
	rm -f tmp.err /tmp/g-s2d.packet
	printf 'size gate -d --force exit: ' >> obs.txt
	MORLOC_VIEW_MAX_BUFFER_BYTES=8 $(NEXUS) view stream.packet -d -o /tmp/g-s2d.packet --force 2>>obs.err; \
	  printf '%s\n' "$$?" >> obs.txt
	rm -f /tmp/g-s2d.packet

	# === Binary-to-tty refusal ===
	# Run the command with its stdio on a pty so the nexus's isatty() guardrail
	# fires, forward the pty output to our stdout, and exit with the command's
	# status. Uses a portable python pty (GNU `script -e -qc` is not on macOS).
	printf 'tty -f voidstar exit: ' >> obs.txt
	python3 -c 'import pty,sys,os; sys.exit(os.waitstatus_to_exitcode(pty.spawn(["sh","-c",sys.argv[1]])))' '$(NEXUS) view data.packet -f voidstar' > tmp.out; \
	  printf '%s\n' "$$?" >> obs.txt
	printf 'tty -f voidstar msg: '  >> obs.txt
	grep -oE 'refusing to write binary' tmp.out | head -n 1 >> obs.txt 2>> obs.err
	rm -f tmp.out
	printf 'tty -f voidstar --force exit: ' >> obs.txt
	python3 -c 'import pty,sys,os; sys.exit(os.waitstatus_to_exitcode(pty.spawn(["sh","-c",sys.argv[1]])))' '$(NEXUS) view data.packet -f voidstar --force' > /dev/null 2>>obs.err; \
	  printf '%s\n' "$$?" >> obs.txt

	# === CLI mutex / -f-vs-packet-flag / -p-on-non-packet ===
	printf 'mutex -s -d exit: ' >> obs.txt
	$(NEXUS) view data.packet -s -d > /dev/null 2>>obs.err; printf '%s\n' "$$?" >> obs.txt
	printf 'mutex -s -f json exit: ' >> obs.txt
	$(NEXUS) view data.packet -s -f json > /dev/null 2>tmp.err; printf '%s\n' "$$?" >> obs.txt
	printf 'mutex -s -f json msg: '  >> obs.txt
	grep -oE 'packet-type flag requires' tmp.err | head -n 1 >> obs.txt 2>> obs.err
	rm -f tmp.err
	# Prepare a non-packet input for the -p check.
	printf '["a","b"]' > raw.json
	printf 'mutex -p raw json exit: ' >> obs.txt
	$(NEXUS) view raw.json -p --schema as > /dev/null 2>tmp.err; printf '%s\n' "$$?" >> obs.txt
	printf 'mutex -p raw json msg: '  >> obs.txt
	grep -oE 'preserve-packet requires' tmp.err | head -n 1 >> obs.txt 2>> obs.err
	rm -f tmp.err

	for args in "missing.packet" "data.packet -f csv"; do \
	  printf 'keep\n' > kept.txt; \
	  $(NEXUS) view $$args -o kept.txt 2>/dev/null; \
	  printf 'failed -o exit %s: ' "$$?" >> obs.txt; cat kept.txt >> obs.txt; \
	done
	rm -f kept.txt

clean:
	rm -rf prog pools __pycache__ *.err
	rm -f stream.packet data.packet raw.json
	rm -rf *-build *build.tmp*
