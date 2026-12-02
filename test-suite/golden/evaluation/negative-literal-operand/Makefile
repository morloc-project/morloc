all:
	rm -f *.err obs.txt
	morloc make -o nexus-py py.loc 2> build.err
	morloc make -o nexus-r r.loc 2>> build.err
	./nexus-py realPow 2.0 > obs.txt 2> obs.err
	./nexus-py intPow 2 >> obs.txt 2>> obs.err
	./nexus-py oddPow 3.0 >> obs.txt 2>> obs.err
	./nexus-r realPow 2.0 >> obs.txt 2>> obs.err
	./nexus-r intPow 2 >> obs.txt 2>> obs.err
	./nexus-r oddPow 3.0 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus-py nexus-r pools __pycache__
	rm -rf *-build *build.tmp*
