all:
	{ $(MAKE) -s lang MOD=py LANG=Py FILE=lib.py; \
	  $(MAKE) -s lang MOD=r LANG=R FILE=lib.R; \
	  $(MAKE) -s lang MOD=cpp LANG=Cpp FILE=lib.hpp; \
	  $(MAKE) -s lang MOD=rust LANG=Rust FILE=lib.rs; } > obs.txt 2> obs.err

lang:
	sed 's/@MOD@/$(MOD)/;s/@LANG@/$(LANG)/;s/@FILE@/$(FILE)/' prog.loc.in > main-$(MOD).loc
	morloc make -o nexus-$(MOD) main-$(MOD).loc 2> build-$(MOD).err
	for c in "held 0" "held 3" "twice 3" "called 0" "choice 0" "choice 3" "making 0" "making 3" "choiceTwice 3"; do \
	  echo "$(MOD) $$c: $$(./nexus-$(MOD) $$c 2> run.err || echo "run failed") $$(grep -o "note: .*" run.err | cut -c7- | tr '\n' ' ')"; \
	done

clean:
	rm -rf nexus-py nexus-r nexus-cpp nexus-rust main-*.loc __pycache__ *.err
	rm -rf *-build *build.tmp*
