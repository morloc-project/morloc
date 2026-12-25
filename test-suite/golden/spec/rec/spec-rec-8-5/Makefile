all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in lent took kept setBeside setIt setNested build optional; do ./nexus $$f 3 >> obs.txt 2>> obs.err; done
	./nexus --keep-null whole '{"xs":[1.5],"o":null,"n":2}' >> obs.txt 2>> obs.err
	./nexus whole '{"xs":[],"o":[2.5],"n":2}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
