all:
	rm -f *.err obs.txt
	timeout 30s morloc make -o nexus main.loc 2> build.err; echo "exit: $$?" > obs.txt
	(grep -q "self-recursive type alias: G" build.err && echo OK || echo MISSING) >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
