all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus gcCount GATTACA 2>> obs.err >> obs.txt
	./nexus fromText GATTACA 2>> obs.err >> obs.txt
	./nexus fromText GATNACA 2>> obs.err >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
