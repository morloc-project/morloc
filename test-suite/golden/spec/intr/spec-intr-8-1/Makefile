VALUE = '{"x":1,"next":{"x":2,"next":{"x":3,"next":null}}}'

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in hashCpp hashPy hashR hashRust hashNexus; do \
	  ./nexus $$f $(VALUE) >> obs.txt 2>> obs.err; \
	done
	./nexus hashElems '[{"x":1,"next":{"x":2,"next":{"x":3,"next":null}}}]' >> obs.txt 2>> obs.err
	sed 's/[][]//g' obs.txt | grep -c '^"[0-9a-f]\{16\}"$$' > hashes.txt
	echo "hashes: $$(cat hashes.txt) distinct: $$(sed 's/[][]//g' obs.txt | sort -u | wc -l | tr -d ' ')" > obs.txt
	rm -f hashes.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
