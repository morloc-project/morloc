# Generated ids and source positions are stripped before comparing. The last
# lines count the entry-time pushes of leaf's label in each generated pool.
all:
	rm -f *.err obs.txt
	for l in cpp rs; do morloc make -o nexus-$$l main-$$l.loc 2>> build.err; done
	for l in cpp rs; do \
	  fs="direct mapped called tried swallowed swallowedLam nestedNamed"; \
	  if [ $$l = cpp ]; then fs="$$fs typed threaded"; else fs="$$fs payload payloadLam"; fi; \
	  for f in $$fs; do \
	    echo "$$l $$f" >> obs.txt; \
	    ./nexus-$$l $$f 3 >> obs.txt 2> run.err || sed -E 's/ \(mid=[0-9]+[^)]*\)//; /^Error: run failed/d' run.err | grep -v "^$$" >> obs.txt; \
	    cat run.err >> obs.err; \
	  done; \
	done
	echo "cpp entry pushes of leaf: $$(grep -cF 'frame_push("\n  at leaf [' nexus-cpp-build/pools/cpp/pool.cpp)" >> obs.txt
	echo "rs entry pushes of leaf: $$(grep -cF 'frame_push("\n  at leaf [' nexus-rs-build/pools/rust/src/main.rs)" >> obs.txt

clean:
	rm -rf nexus-* pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
