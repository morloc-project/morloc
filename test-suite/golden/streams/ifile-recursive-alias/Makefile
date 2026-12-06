all:
	rm -f *.err obs.txt t.dat
	morloc make -o nexus main.loc 2> build.err
	./nexus writeT t.dat >> obs.txt 2> obs.err
	./nexus readT t.dat >> obs.txt 2>> obs.err
	./nexus readKid t.dat >> obs.txt 2>> obs.err
	rm -f t.dat

clean:
	rm -rf nexus pools __pycache__ *.err t.dat
	rm -rf *-build *build.tmp*
