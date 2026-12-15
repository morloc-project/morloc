all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus complement GATTACA 2>> obs.err >> obs.txt
	./nexus flip xxyx 2>> obs.err >> obs.txt
	./nexus sameType 1 2>> obs.err >> obs.txt
	./nexus firstBad GATNACA 2>> obs.err >> obs.txt
	./nexus firstBad GATTACA 2>> obs.err >> obs.txt
	morloc make -o bad clash.loc 2> bad.err && echo UNEXPECTED >> obs.txt || grep -o "would share the C++ namespace dna" bad.err >> obs.txt

clean:
	rm -rf nexus bad pools __pycache__ *.err
	rm -rf *-build *build.tmp*
