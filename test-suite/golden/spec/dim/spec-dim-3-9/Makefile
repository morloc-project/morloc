all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus rest 2 '[]' >> obs.txt 2>&1 || true
	./nexus rest -- -5 '[]' >> obs.txt 2>&1 || true
	./nexus rest 2 '[[1,2,3]]' >> obs.txt 2>&1 || true
	./nexus maybeRest 2 null >> obs.txt 2>&1 || true
	./nexus maybeRest -- -5 null >> obs.txt 2>&1 || true
	./nexus rolls 5 '[]' >> obs.txt 2>&1 || true
	./nexus span 2 2 '[]' >> obs.txt 2>&1 || true
	./nexus span 3 2 '[]' >> obs.txt 2>&1 || true
	./nexus tails '[]' >> obs.txt 2>&1 || true
	./nexus squares '[]' >> obs.txt 2>&1 || true
	./nexus squares '[[1,2,3]]' >> obs.txt 2>&1 || true
	./nexus pad '[]' '[1,2,3]' >> obs.txt 2>&1 || true
	./nexus pad '[]' '[1,2]' >> obs.txt 2>&1 || true
	./nexus pad '[]' '[]' >> obs.txt 2>&1 || true
	./nexus halves '[]' >> obs.txt 2>&1 || true
	./nexus bins 3 '[]' >> obs.txt 2>&1 || true
	./nexus bins 0 '[]' >> obs.txt 2>&1 || true
	./nexus free 0 >> obs.txt 2>&1 || true
	./nexus free -- -1 >> obs.txt 2>&1 || true
	./nexus factor '[]' '[]' null >> obs.txt 2>&1 || true
	./nexus factor '[]' '[]' '[1]' >> obs.txt 2>&1 || true
	./nexus factor '[1]' '[]' null >> obs.txt 2>&1 || true
	./nexus chain '[]' '[]' '[]' '[]' >> obs.txt 2>&1 || true
	./nexus chain '[]' '[]' '[1]' '[1]' >> obs.txt 2>&1 || true
	./nexus chain '[]' '[]' '[1]' '[]' >> obs.txt 2>&1 || true
	if morloc make -o product product.loc 2> product.err; then echo UNEXPECTED >> obs.txt; else grep -o 'In .*' product.err >> obs.txt; fi

clean:
	rm -rf nexus product pools *.err __pycache__
	rm -rf *-build *build.tmp*
