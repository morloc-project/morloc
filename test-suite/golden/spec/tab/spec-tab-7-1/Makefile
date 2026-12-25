all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	grep "skipping export" build.err >> obs.txt
	./nexus -h | sed -n '/^Commands/,/^$$/p' >> obs.txt
	for c in joinedRows named "viaPy 3" "viaR 4"; do ./nexus $$c >> obs.txt 2>> obs.err; done
	for c in joined "pick x" "countdown x 3"; do ./nexus $$c >> obs.txt 2> skipped.err && echo UNEXPECTED >> obs.txt || echo REFUSED >> obs.txt; done
	morloc make -o refused refused.loc 2> refused.err && echo UNEXPECTED >> obs.txt || echo REFUSED >> obs.txt
	grep "TAB-7" refused.err >> obs.txt

clean:
	rm -rf nexus refused pools __pycache__ *.err
	rm -rf *-build *build.tmp*
