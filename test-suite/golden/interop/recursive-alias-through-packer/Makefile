all:
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err; echo "exit: $$?" > obs.txt
	grep -o "The recursive type 'T' recurs through 'Map'" build.err >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
