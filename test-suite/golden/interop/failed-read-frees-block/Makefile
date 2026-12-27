all:
	rm -f *.err obs.txt
	for x in rust cpp; do \
	  morloc make -o nexus-$$x $$x.loc 2>> build.err; \
	  ./nexus-$$x grows 200000 >> obs.txt 2>> obs.err; \
	done

clean:
	rm -rf nexus-* pools *err *-build *build.tmp*
