all:
	rm -f *.err *.out
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus dna GATTACA >> obs.txt 2>> obs.err; echo "|" >> obs.txt
	./nexus -f json dna GATTACA >> obs.txt 2>> obs.err
	./nexus dna GATTACA --seq=s.out > /dev/null 2>> obs.err && cat s.out >> obs.txt; echo "|" >> obs.txt
	./nexus many GAT >> obs.txt 2>> obs.err; echo "|" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err *.out
	rm -rf *-build *build.tmp*
