all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus sums '[1,2,3]' > obs.txt 2> obs.err
	./nexus boxes 4 >> obs.txt 2>> obs.err
	./nexus first '[5,6]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus* pools *.err *-build *build.tmp*
