all:
	rm -f *.err obs.txt
	for x in py cpp rust r; do \
	  morloc make -o nexus-$$x $$x.loc 2>> build.err; \
	  ./nexus-$$x go v >> obs.txt 2>> obs.err; \
	done

clean:
	rm -rf nexus-* pools __pycache__ *err *-build *build.tmp*
