all:
	morloc make -o nexus main.loc 2> build.err
	morloc make --debug -o nexus-debug main.loc 2>> build.err
	{ for c in "oddPy 9" "oddR 9" "oddCpp 9" "fnPy 5" "fnR 5" "fnCpp 5" "fnRust 5" "unitPy 1" "unitR 1" "unitCpp 1" "failPy 1" "failR 1" "failCpp 1" "kept 1"; do \
	  echo "$$c $$(./nexus $$c) $$(./nexus-debug $$c)"; \
	done; } > obs.txt 2> obs.err
	for c in failPy failR failCpp; do ./nexus-debug $$c 500 2>&1 | grep -o '^too big\|^  at [a-zA-Z]*' >> obs.txt; done

clean:
	rm -rf nexus nexus-debug __pycache__ *.err
	rm -rf *-build *build.tmp*
