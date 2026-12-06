all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus f 1 > obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ log *.err
	rm -rf *-build *build.tmp*
