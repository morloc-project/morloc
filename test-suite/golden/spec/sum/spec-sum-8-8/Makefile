all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus comp GATTACA 2>> obs.err >> obs.txt
	./nexus codes TGCA 2>> obs.err >> obs.txt
	./nexus lt T G 2>> obs.err >> obs.txt
	./nexus lt A C 2>> obs.err >> obs.txt
	./nexus ltRust T G 2>> obs.err >> obs.txt
	./nexus ltRust A C 2>> obs.err >> obs.txt
	./nexus pick 2>> obs.err >> obs.txt
	./nexus vec GCA 2>> obs.err >> obs.txt
	./nexus vec GC 2>> obs.err >> obs.txt || echo "vec GC refused" >> obs.txt
	./nexus comp GAUC 2>> obs.err >> obs.txt || echo "comp GAUC refused" >> obs.txt
	./nexus odd '{"name":"r","bases":"\u0000\"\\a\u00ff"}' 2>> obs.err | od -An -v -tx1 | tr -d ' \n' >> obs.txt; echo >> obs.txt
	./nexus odd '{"name":"r","bases":["a"]}' 2>> obs.err >> obs.txt || echo "odd array refused" >> obs.txt
	./nexus odd '{"name":"r","bases":"b"}' 2>> obs.err >> obs.txt || echo "odd b refused" >> obs.txt
	./nexus --keep-null maybe null 2>> obs.err >> obs.txt
	./nexus maybe CAT 2>> obs.err >> obs.txt
	./nexus viaAlias ACGT 2>> obs.err >> obs.txt
	./nexus inc 41 2>> obs.err >> obs.txt

clean:
	rm -rf nexus pools log
	rm -rf *-build *build.tmp*
	rm -f *.err
