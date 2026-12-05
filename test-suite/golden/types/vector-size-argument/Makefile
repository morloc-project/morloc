all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus widths '{"a":[1],"b":[2]}' > obs.txt 2> obs.err
	if morloc make -o argument argument.loc 2> argument.err; then echo UNEXPECTED >> obs.txt; else (grep -q "^argument.loc:" argument.err && grep -q "In 'total': a length is Size r, which counts the fields of a row" argument.err && echo OK || echo MISSING) >> obs.txt; fi
	morloc make -o literal literal.loc 2> literal.err
	./literal count '[1.0,2.0]' >> obs.txt 2>> obs.err
	./literal count '[1.0,2.0,3.0]' >> obs.txt 2>&1 || true
	./literal countAlias '[1.0,2.0]' >> obs.txt 2>> obs.err
	./literal countAlias '[1.0]' >> obs.txt 2>&1 || true

clean:
	rm -rf nexus argument literal pools *err __pycache__
	rm -rf *-build *build.tmp*
