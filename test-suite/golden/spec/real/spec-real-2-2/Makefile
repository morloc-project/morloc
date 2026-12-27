all:
	rm -f obs.txt *.err
	morloc make -o nexus main.loc 2> build.err
	for f in inPy inCpp fromPy fromCpp nested made; do ./nexus $$f 1 >> obs.txt 2>> obs.err; done
	./nexus mapped '[1,2]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
