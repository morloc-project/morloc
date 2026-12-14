all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus viaCtor 5 >> obs.txt 2>> obs.err
	./nexus viaTup 5 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *err __pycache__
	rm -rf *-build *build.tmp*
