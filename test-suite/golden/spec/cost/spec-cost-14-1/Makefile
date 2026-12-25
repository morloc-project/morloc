all:
	rm -f *.err obs.txt
	morloc dump placement main.loc 2> build.err > obs.txt
	morloc make -o nexus main.loc 2>> build.err
	./nexus countFrom 50 >> obs.txt
	if morloc dump placement -v main.loc > check.err 2> /dev/null && ! grep -q 'cost check' check.err; then echo "OK: built placement costs the least" >> obs.txt; else echo "UNEXPECTED: built placement does not cost the least found" >> obs.txt; fi

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
