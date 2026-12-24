all:
	morloc make -o nexus main.loc 2> build.err
	for c in probePy probeR probeCpp probeRust; do \
	  for a in "-1 -1" "1048576 -1" "4503599627370496 -1" "-1 1000000"; do \
	    ./nexus $$c -- $$a > one.out 2>&1; cat one.out >> obs.err; \
	    grep -E '^"ok|payload|refused' one.out; \
	  done; \
	done > obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err one.out
	rm -rf *-build *build.tmp*
