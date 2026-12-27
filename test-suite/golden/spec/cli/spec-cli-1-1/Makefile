all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	printf '"quoted"\n' > quoted.txt
	printf '"a,b",c\n' > csv.txt
	printf 'null\n' > null.txt
	printf '"null"\n' > nullstr.txt
	printf 'a\n\n' > newlines.txt
	printf '' > empty.txt
	printf 'a b\nnull\n"null"\n"x\\ty"\n\n' > list.txt
	printf 'p,null\nq,"r, s"\n' > rows.txt
	printf '[1,2]' > data.json
	./nexus -f packet emit > stream.pkt 2>> obs.err
	./nexus -f packet nums '[4,5]' > list.pkt 2>> obs.err
	head -c $$(($$(wc -c < stream.pkt) - 40)) stream.pkt > cut.pkt
	for a in null '"a"' 'a b'; do ./nexus text "$$a"; done >> obs.txt 2>> obs.err
	echo "--- ?Str" >> obs.txt
	for a in null '"null"' '"a b"' '"open' 'a b' ''; do ./nexus --keep-null opt "$$a"; done >> obs.txt 2>> obs.err
	echo "--- files" >> obs.txt
	for f in quoted csv null nullstr newlines empty; do ./nexus textFile $$f.txt; ./nexus --keep-null optFile $$f.txt; done >> obs.txt 2>> obs.err
	./nexus textFile - < quoted.txt >> obs.txt 2>> obs.err
	./nexus textFile - < empty.txt >> obs.txt 2>> obs.err
	echo "--- lists" >> obs.txt
	./nexus optMany a null '"null"' >> obs.txt 2>> obs.err
	./nexus optList list.txt >> obs.txt 2>> obs.err
	./nexus optRows rows.txt >> obs.txt 2>> obs.err
	./nexus setText --label null --tag a --tag null >> obs.txt 2>> obs.err
	./nexus setText --label '"null"' >> obs.txt 2>> obs.err
	echo "--- streams" >> obs.txt
	for c in total drainAll; do \
	  for p in stream list; do ./nexus $$c $$p.pkt; ./nexus $$c - < $$p.pkt; cat $$p.pkt | ./nexus $$c -; done; \
	done >> obs.txt 2>> obs.err
	for c in total drainAll; do if cat cut.pkt | ./nexus $$c - > /dev/null 2>> obs.err; then echo UNEXPECTED; else echo OK; fi; done >> obs.txt
	if ./nexus drainAll data.json 2>&1 | grep -qF "'data.json' is not a morloc stream"; then echo OK; else echo UNEXPECTED; fi >> obs.txt
