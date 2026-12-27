all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus go 3 > obs.txt 2> obs.err

clean:
	rm -rf nexus nexus-* pools *.err *-build *build.tmp*
