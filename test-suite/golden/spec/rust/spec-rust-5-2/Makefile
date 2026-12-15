all:
	rm -f obs.txt *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus slice '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus owned '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus lent '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus generic '["a","b"]' >> obs.txt 2>> obs.err
	./nexus generic '[]' >> obs.txt 2>> obs.err
	./nexus nested '[[1],[2,3]]' >> obs.txt 2>> obs.err
	if morloc make -o badnexus bad.loc > bad.out 2>&1; then echo "&Vec accepted" >> obs.txt; else grep -o "RUST-5: a sourced Rust function cannot take \`&Vec<i64>\`" bad.out | head -1 >> obs.txt; fi

clean:
	rm -rf nexus badnexus pools *.err bad.out
	rm -rf *-build *build.tmp*
