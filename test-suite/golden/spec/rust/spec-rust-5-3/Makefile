all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in len rest file item last twice; do ./nexus $$f '["abc",0]' >> obs.txt 2>> obs.err; ./nexus $$f '[null,0]' >> obs.txt 2>> obs.err; done
	./nexus onPath Makefile >> obs.txt 2>> obs.err
	./nexus onPath absent >> obs.txt 2>> obs.err
	./nexus sum '[[1.5,2],0]' >> obs.txt 2>> obs.err
	./nexus sum '[null,0]' >> obs.txt 2>> obs.err
	./nexus counted 3 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
