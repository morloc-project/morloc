all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	for c in ints reals nested sameTypeP sameTypeS viaLet pointFree added selected dropped renamed onlyCondition passedOn otherName turns inR; do echo "$$c $$(./nexus $$c 2>> obs.err)" >> obs.txt; done
	morloc make -o refused refused.loc 2> refused.err && echo UNEXPECTED >> obs.txt || echo REFUSED >> obs.txt

clean:
	rm -rf nexus refused pools __pycache__ *.err
	rm -rf *-build *build.tmp*
