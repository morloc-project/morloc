all:
	morloc make -o nexus main.loc 2> build.err
	for c in pyR pyCpp pyRust rPy rCpp rRust cppPy cppR cppRust rustPy rustR rustCpp; do \
	  for n in 0 3; do echo "$$c $$n $$(./nexus $$c $$n 2>&1 | grep -E -o 'run failed|[a-z]+ cannot send|^\[.*' | tr '\n' ' ')"; done; \
	done > obs.txt 2>> obs.err
