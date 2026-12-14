all:
	rm -f *.err obs.txt
	if morloc make -o nexus main.loc 2> build.err; then echo UNEXPECTED > obs.txt; else (grep -q 'Futhark sources from more than one file' build.err && grep -q 'x.fut' build.err && grep -q 'y.fut' build.err && echo OK || echo MISSING) > obs.txt; fi

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
