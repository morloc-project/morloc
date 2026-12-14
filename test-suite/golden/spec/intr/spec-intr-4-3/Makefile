all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in langPy langCpp langR langRust langNexus langPyInCpp langShared langWhere langTop; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f >> obs.txt 2>> obs.err || echo failed >> obs.txt; \
	done

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
