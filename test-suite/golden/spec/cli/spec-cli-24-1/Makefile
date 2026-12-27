all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for h in 'name,chrom' 'chrom,name' ' Chrom,NAME ' '"chrom","name"' '\357\273\277name,chrom'; do \
	  printf "$$h\nchr17,tp53\n" > genes.csv; \
	  if ./nexus genes genes.csv 2>> obs.err >> obs.txt; then echo UNEXPECTED >> obs.txt; else echo refused >> obs.txt; fi; \
	done
	printf 'chrom\tname\nchr17\ttp53\n' > genes.tsv
	if ./nexus genes genes.tsv 2>> obs.err >> obs.txt; then echo UNEXPECTED >> obs.txt; else echo refused >> obs.txt; fi
	printf 'name,tp53\nname,chrom\n' > genes.csv
	./nexus genes genes.csv >> obs.txt 2>> obs.err
	printf '{"name":"name","chrom":"chrom"}\n' > genes.jsonl
	./nexus genes genes.jsonl >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools genes.* *.err
	rm -rf *-build *build.tmp*
