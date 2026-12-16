all:
	rm -f *.err obs.txt
	morloc dump placement main.loc > obs.txt 2> build.err

clean:
	rm -rf nexus nexus-build pools __pycache__ *-build *build.tmp*
	rm -f *.err *.txt.tmp a.out b.out c.out d.out dump.out
