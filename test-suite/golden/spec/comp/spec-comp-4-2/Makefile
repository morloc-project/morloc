all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- quick -h ---" >> obs.txt
	./nexus quick -h >> obs.txt 2>> obs.err
	echo "--- batch -h ---" >> obs.txt
	./nexus batch -h >> obs.txt 2>> obs.err
	echo "--- runs ---" >> obs.txt
	./nexus quick r1 >> obs.txt 2>> obs.err
	./nexus quick --threads 2 --format bam r1 >> obs.txt 2>> obs.err
	./nexus batch r2 >> obs.txt 2>> obs.err
	./nexus batch --gap-open 7 r2 >> obs.txt 2>> obs.err
	./nexus quick --gap-open 7 r1 >> obs.txt 2>> obs.err || echo "quick --gap-open refused" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err *.manifest
	rm -rf *-build *build.tmp*
