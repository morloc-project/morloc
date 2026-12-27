all:
	rm -f *.err obs.txt
	morloc make -o nexus-used used.loc 2> build.err
	./nexus-used half 8 > obs.txt 2> obs.err
	./nexus-used half 7 >> obs.txt 2>> obs.err
	morloc make -o nexus-unused unused.loc 2>> build.err
	./nexus-unused half 8 >> obs.txt 2>> obs.err
	./nexus-unused half 7 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus-* pools *.err *-build *build.tmp*
