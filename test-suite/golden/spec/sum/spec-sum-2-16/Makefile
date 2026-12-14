all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus boxPy 1 >> obs.txt 2>> obs.err
	./nexus boxCpp 2 >> obs.txt 2>> obs.err
	./nexus boxR 3 >> obs.txt 2>> obs.err
	./nexus boxRust 4 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err *-build *build.tmp*
