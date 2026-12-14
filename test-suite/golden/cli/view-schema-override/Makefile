MHOME := $${MORLOC_HOME:-$$HOME/.local/share/morloc}
NEXUS := $(MHOME)/bin/morloc-nexus

all:
	rm -f *.err out.d out.s
	: > obs.txt
	morloc make -o prog main.loc 2> build.err
	./prog mkStream stream.packet 2>> obs.err
	./prog mkData   data.packet   2>> obs.err
	for case in "data.packet -d -o out.d" "data.packet -s -o out.s" "data.packet -f json" \
	            "stream.packet -d -o out.d --force" "stream.packet -s -o out.s" "stream.packet -f json"; do \
	  for s in as aj 'a<int>j' a:3j; do \
	    rm -f out.d out.s; \
	    $(NEXUS) view $$case --schema "$$s" > tmp.out 2> tmp.err; \
	    printf '%s --schema %s: exit %s' "$$case" "$$s" "$$?" >> obs.txt; \
	    grep -oE 'does not mean the type|language hints' tmp.err | head -n 1 | sed 's/^/ /' | tr -d '\n' >> obs.txt; \
	    printf '\n' >> obs.txt; \
	  done; \
	done
	$(NEXUS) view data.packet -d -o out.d --schema aj 2>> obs.err
	if cmp -s data.packet out.d; then echo "data -> data keeps the input: yes"; else echo "data -> data keeps the input: no"; fi >> obs.txt
	rm -f tmp.out tmp.err out.d out.s

clean:
	rm -f prog *.err stream.packet data.packet out.d out.s tmp.out tmp.err
	rm -rf pools __pycache__
	rm -rf *-build *build.tmp*
