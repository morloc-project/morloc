all:
	: > obs.txt
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus nCpp GAT >> obs.txt 2>> obs.err
	./nexus nPy GAT >> obs.txt 2>> obs.err
	./nexus nR GAT >> obs.txt 2>> obs.err
	./nexus nRust GAT >> obs.txt 2>> obs.err
	./nexus nNexus GAT >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
