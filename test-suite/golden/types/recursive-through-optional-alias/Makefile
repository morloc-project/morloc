all:
	rm -f *.err
	: > obs.txt
	for f in pure sourced; do morloc make -o nexus $$f.loc 2> $$f.err; echo "$$f exit: $$?" >> obs.txt; grep -o "Mutual recursion between type definitions is not supported" $$f.err >> obs.txt; done

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
