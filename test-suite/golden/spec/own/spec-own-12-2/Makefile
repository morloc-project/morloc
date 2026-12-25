all:
	rm -f obs.txt *.err
	morloc make -o nexus main.loc 2> build.err
	python3 -c 'print([float(i) for i in range(300000)])' > xs.json
	python3 -c 'print("\"" + "ab\u00e9" * 500000 + "\"")' > s.json
	python3 -c 'print("ACGT" * 500000, end="")' > dna.txt
	for f in lent owned twice reused; do echo "== $$f" >> obs.txt; ./nexus $$f xs.json >> obs.txt 2>> obs.err; done
	echo "== branch" >> obs.txt
	./nexus branch true xs.json >> obs.txt 2>> obs.err
	./nexus branch false xs.json >> obs.txt 2>> obs.err
	echo "== text" >> obs.txt
	./nexus text s.json >> obs.txt 2>> obs.err
	echo "== textBoth" >> obs.txt
	./nexus textBoth s.json >> obs.txt 2>> obs.err
	echo "== narrow" >> obs.txt
	./nexus narrow s.json >> obs.txt 2>> obs.err
	echo "== bases" >> obs.txt
	./nexus bases dna.txt >> obs.txt 2>> obs.err
	printf '' > none.txt
	./nexus bases none.txt >> obs.txt 2>> obs.err
	echo "== small" >> obs.txt
	./nexus small a '[1,2.5]' >> obs.txt 2>> obs.err
	./nexus small ab '[1,2.5]' >> obs.txt 2>> obs.err
	./nexus small abc '[1,2.5]' >> obs.txt 2>> obs.err
	./nexus small abcde '[1,2.5]' >> obs.txt 2>> obs.err
	./nexus small a '[]' >> obs.txt 2>> obs.err
	echo "== viaPy" >> obs.txt
	./nexus viaPy 300000 >> obs.txt 2>> obs.err
	echo "== kept" >> obs.txt
	./nexus kept '[1,2]' >> obs.txt 2>> obs.err
	echo "== inner" >> obs.txt
	./nexus inner '[1,2]' '[3,4]' >> obs.txt 2>> obs.err
	echo "== generic" >> obs.txt
	./nexus generic abc >> obs.txt 2>> obs.err
	echo "== folded" >> obs.txt
	./nexus folded '[1,2]' >> obs.txt 2>> obs.err
	echo "== mixed" >> obs.txt
	./nexus mixed 3 '[1,2]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *.json dna.txt none.txt __pycache__
	rm -rf *-build *build.tmp*
