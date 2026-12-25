all:
	rm -f *.err obs.txt
	morloc dump main.loc > obs.txt 2> obs.err; echo "exit:$$?" >> obs.txt
	grep '^dump:' obs.err >> obs.txt
	grep -c 'Cannot unify\|cannot unify\|error' obs.err > /dev/null && echo "error reported" >> obs.txt

clean:
	rm -rf nexus nexus-build pools __pycache__ *-build *build.tmp*
	rm -f *.err *.txt.tmp a.out b.out c.out d.out dump.out
