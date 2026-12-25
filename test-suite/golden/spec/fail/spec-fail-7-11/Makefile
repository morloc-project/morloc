all:
	morloc make -o nexus main.loc 2> build.err
	{ for c in "cached 0" "cached -90" "cached 5" "cached 5"; do echo "$$c: $$(./nexus $$c 2>&1 | head -n 1)"; done; \
	  for n in 0 5; do for c in nativeRec recResult nestedLet twice mapped rPacker oddMessage; do \
	    printf '%s\n' "$$c $$n: $$(./nexus $$c $$n 2>&1 | grep -v "^  at \|^Error (")"; \
	  done; done; \
	  echo "loopSends 5: $$(./nexus loopSends 5)"; \
	  for c in twice loopSend; do \
	    echo "packings of $$c: $$(morloc dump pools -t $$c main.loc 2>&1 | sed -n '/pool py/,/pool/p' | grep -c 's[0-9]* = serialize(')"; \
	  done; \
	  echo "round trips: $$(morloc dump pools main.loc 2>&1 | grep -c 'deserialize(serialize(')"; } > obs.txt 2> obs.err
