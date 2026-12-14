all:
	rm -f *.err obs.txt dna.txt nl.txt one.txt lines.txt
	morloc make -o nexus main.loc 2> build.err
	printf 'GATTACA\n' > dna.txt
	printf 'BB\n' > nl.txt
	printf 'T\n' > one.txt
	printf 'GA\nTT\n' > lines.txt
	./nexus tok -- -A-C 2>> obs.err >> obs.txt
	./nexus tok - 2>> obs.err >> obs.txt
	./nexus opt 2>> obs.err >> obs.txt
	./nexus opt --bases -AC 2>> obs.err >> obs.txt
	./nexus file dna.txt 2>> obs.err >> obs.txt
	./nexus fileOne one.txt 2>> obs.err >> obs.txt
	./nexus fileNl nl.txt 2>> obs.err >> obs.txt
	./nexus --keep-null maybe null 2>> obs.err >> obs.txt
	./nexus maybe TAG 2>> obs.err >> obs.txt
	./nexus lines lines.txt 2>> obs.err >> obs.txt
	./nexus file GATTACA 2>> obs.err >> obs.txt || echo "file token refused" >> obs.txt

clean:
	rm -rf nexus pools log
	rm -rf *-build *build.tmp*
	rm -f *.err dna.txt nl.txt one.txt lines.txt
