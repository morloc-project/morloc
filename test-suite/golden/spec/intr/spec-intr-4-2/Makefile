all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in schemaPy typeofPy schemaCpp typeofCpp; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f 1 >> obs.txt 2>> obs.err || echo failed >> obs.txt; \
	done
	for f in letCpp wherePy letNexus whereNexus letTypeofCpp bothPy ioPy lamPy; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f 1 >> obs.txt 2>> obs.err || echo failed >> obs.txt; \
	done
	for f in schemaR typeofR; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f 1180591620717411303424 >> obs.txt 2>> obs.err || echo failed >> obs.txt; \
	done

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
