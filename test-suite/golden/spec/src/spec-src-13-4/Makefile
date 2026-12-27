all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus lens '["a","bcd"]' > obs.txt 2> obs.err
	./nexus both 5 >> obs.txt 2>> obs.err
	./nexus both 0 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
