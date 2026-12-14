all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus viaCpp 2 5 >> obs.txt 2>> obs.err
	./nexus viaR 2 5 >> obs.txt 2>> obs.err
	./nexus probe 7 2>> obs.err | python3 -c "import json, sys; print(json.load(sys.stdin))" >> obs.txt
	./nexus textSchema 7 >> obs.txt 2> text.err || true
	echo "text schema refused: $$(grep -c "morloc_put_value: a schema must be an entry of the pool's schema table, not character" text.err)" >> obs.txt
	./nexus textTable 7 >> obs.txt 2> table.err || true
	echo "text table entry refused: $$(grep -c "morloc_schema_table: entry 0 is not a list of a string and a string or NULL" table.err)" >> obs.txt
	./nexus pairTable 7 >> obs.txt 2> pair.err || true
	echo "pair of two types refused: $$(grep -c "morloc_schema_table: schema error: schema table entry 0: .* mean different types" pair.err)" >> obs.txt

clean:
	rm -rf nexus nexus-build pools *.err
	rm -rf *-build *build.tmp*
