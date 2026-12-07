all:
	rm -f *.err obs.txt *.dat
	morloc make -o nexus main.loc 2> build.err
	./nexus writeP p.dat >> obs.txt 2> obs.err
	python3 respell.py p.dat '&11am21vj4kids^11' '&1Xam21vj4kids^1X' 2>> obs.err
	./nexus appendPy p.dat >> obs.txt 2>> obs.err
	./nexus appendCpp p.dat >> obs.txt 2>> obs.err
	python3 check.py p.dat '&1Xam21vj4kids^1X' '&11am21vj4kids^11' >> obs.txt 2>> obs.err
	./nexus readPy p.dat >> obs.txt 2>> obs.err
	./nexus readCpp p.dat >> obs.txt 2>> obs.err
	./nexus nextCpp p.dat >> obs.txt 2>> obs.err
	rm -f *.dat

clean:
	rm -rf nexus pools __pycache__ *.err *.dat
	rm -rf *-build *build.tmp*
