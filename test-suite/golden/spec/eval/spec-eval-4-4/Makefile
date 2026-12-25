all:
	{ $(MAKE) -s lang MOD=py LANG=Py FILE=lib.py; \
	  $(MAKE) -s lang MOD=r LANG=R FILE=lib.R; \
	  $(MAKE) -s lang MOD=cpp LANG=Cpp FILE=lib.hpp; \
	  $(MAKE) -s lang MOD=rust LANG=Rust FILE=lib.rs; } > obs.txt 2> obs.err

lang:
	sed 's/@MOD@/$(MOD)/;s/@LANG@/$(LANG)/;s/@FILE@/$(FILE)/' prog.loc.in > main-$(MOD).loc
	morloc make -o nexus-$(MOD) main-$(MOD).loc 2> build-$(MOD).err
	for c in "arm 5" "arm 3" "armTwice 5" "armTwice 3" "armTwice 1"; do \
	  echo "$(MOD) $$c: $$(./nexus-$(MOD) $$c || echo "run failed")"; \
	done

clean:
	rm -rf nexus-py nexus-r nexus-cpp nexus-rust main-*.loc __pycache__ *.err
	rm -rf *-build *build.tmp*
