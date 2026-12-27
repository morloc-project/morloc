all:
	rm -f *.err obs.txt
	morloc make -o nexus-within within.loc 2> build.err
	./nexus-within inside 3 4 > obs.txt 2> obs.err
	./nexus-within inside 3 0 >> obs.txt 2>> obs.err
	morloc make -o nexus-crossing crossing.loc 2>> build.err
	./nexus-crossing crossing 3 4 >> obs.txt 2>> obs.err
	./nexus-crossing crossing 3 0 >> obs.txt 2>> obs.err

clean:
	rm -rf __pycache__
	rm -rf nexus nexus-* pools *.err *-build *build.tmp*
