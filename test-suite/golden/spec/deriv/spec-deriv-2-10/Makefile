all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus pooledPy 2>> obs.err >> obs.txt
	./nexus listedPy GATC 2>> obs.err >> obs.txt
	./nexus pooledCpp 2>> obs.err >> obs.txt
	./nexus listedCpp GATC 2>> obs.err >> obs.txt
	./nexus pooledR 2>> obs.err >> obs.txt
	./nexus listedR GATC 2>> obs.err >> obs.txt
	./nexus pooledRust 2>> obs.err >> obs.txt
	./nexus listedRust GATC 2>> obs.err >> obs.txt
	./nexus pure G 2>> obs.err >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
