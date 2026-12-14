all:
	rm -f *.err obs.txt *.dat
	morloc make -o nexus main.loc 2> build.err
	./nexus writeP p.dat >> obs.txt 2> obs.err
	./nexus readP p.dat >> obs.txt 2>> obs.err
	python3 oldstyle.py p.dat '&11a^11' '&1Xa^1X' 2>> obs.err
	./nexus readP p.dat >> obs.txt 2>> obs.err
	./nexus writeR r.dat >> obs.txt 2>> obs.err
	./nexus readR r.dat >> obs.txt 2>> obs.err
	./nexus writeT t.dat >> obs.txt 2>> obs.err
	./nexus readT t.dat >> obs.txt 2>> obs.err
	rm -f *.dat

clean:
	rm -rf nexus pools __pycache__ *.err *.dat
	rm -rf *-build *build.tmp*
