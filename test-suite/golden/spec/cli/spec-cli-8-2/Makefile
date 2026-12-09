all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus dna GAT --same >> obs.txt 2>> obs.err; echo "|" >> obs.txt
	./nexus dna GAT --twice >> obs.txt 2>> obs.err; echo "|" >> obs.txt
	./nexus batches >> obs.txt 2>> obs.err; echo "|" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
