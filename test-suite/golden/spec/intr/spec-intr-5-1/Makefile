all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	printf 'version distinct: ' >> obs.txt
	for f in versionPy versionCpp versionR versionNexus; do ./nexus $$f 2>> obs.err; done | sort -u | wc -l | tr -d ' ' >> obs.txt
	printf 'compiled distinct: ' >> obs.txt
	for f in compiledPy compiledCpp compiledR compiledNexus; do ./nexus $$f 2>> obs.err; done | sort -u | wc -l | tr -d ' ' >> obs.txt
	./nexus compiledNexus | grep -cE '^"[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z"$$' >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
