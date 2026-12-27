all:
	rm -f *.err obs.txt
	for x in py cpp rust r; do \
	  echo $$x >> obs.txt; \
	  morloc make -o nexus-$$x $$x.loc 2>> build.err; \
	  ./nexus-$$x power 3 4 >> obs.txt 2>> obs.err; \
	  ./nexus-$$x power -3 0 >> obs.txt 2>> obs.err; \
	  ./nexus-$$x caught 2 -1 >> obs.txt 2>> obs.err; \
	  ./nexus-$$x caught 1 -1 >> obs.txt 2>> obs.err; \
	  ./nexus-$$x wide 4294967296 >> obs.txt 2>> obs.err; \
	  ./nexus-$$x real 4 >> obs.txt 2>> obs.err; \
	done

clean:
	rm -rf nexus-* pools __pycache__ *err *-build *build.tmp*
