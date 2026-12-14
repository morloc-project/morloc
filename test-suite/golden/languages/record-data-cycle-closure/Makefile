all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus viaA 3 >> obs.txt 2> obs.err
	./nexus viaB 5 >> obs.txt 2>> obs.err
	./nexus viaAP 7 >> obs.txt 2>> obs.err
	./nexus viaBP 9 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
