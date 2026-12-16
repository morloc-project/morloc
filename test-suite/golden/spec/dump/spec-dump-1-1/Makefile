all:
	rm -f *.err obs.txt a.out b.out c.out d.out
	morloc dump main.loc > a.out 2> build.err
	morloc dump placement main.loc > b.out 2>> build.err
	morloc dump > c.out 2>> build.err
	morloc dump placement > d.out 2>> build.err
	cmp -s a.out b.out && echo "default stage is placement" > obs.txt || echo "default stage differs" > obs.txt
	cmp -s a.out c.out && echo "default script is main.loc" >> obs.txt || echo "default script differs" >> obs.txt
	cmp -s a.out d.out && echo "a stage alone is the stage" >> obs.txt || echo "stage alone differs" >> obs.txt
	if morloc dump pools main.loc extra > /dev/null 2> args.err; then echo "extra argument accepted" >> obs.txt; else cat args.err >> obs.txt; fi

clean:
	rm -rf nexus nexus-build pools __pycache__ *-build *build.tmp*
	rm -f *.err *.txt.tmp a.out b.out c.out d.out dump.out
