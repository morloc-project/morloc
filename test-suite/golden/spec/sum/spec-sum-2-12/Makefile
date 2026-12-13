all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus -h | grep -E '^  (nameA|nameB|X|Y|Z) ' >> obs.txt 2>> obs.err
	./nexus nameA X >> obs.txt 2>> obs.err
	./nexus nameB X >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err *.manifest
	rm -rf *-build *build.tmp*
