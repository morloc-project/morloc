all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus runR 3 >> obs.txt 2> obs.err
	./nexus runC 5 >> obs.txt 2>> obs.err
	./nexus runP 7 >> obs.txt 2>> obs.err
	./nexus callInR 9 >> obs.txt 2>> obs.err
	./nexus callInC 11 >> obs.txt 2>> obs.err
	./nexus applyInR 13 >> obs.txt 2>> obs.err
	./nexus bareR 15 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
