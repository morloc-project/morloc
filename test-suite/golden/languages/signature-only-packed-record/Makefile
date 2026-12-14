all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus inC 5 >> obs.txt 2>> obs.err
	./nexus inR 5 >> obs.txt 2>> obs.err
	./nexus fromPyC 7 >> obs.txt 2>> obs.err
	./nexus fromPyR 7 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err *.manifest
	rm -rf *-build *build.tmp*
