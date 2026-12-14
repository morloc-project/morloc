all:
	: > obs.txt
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus cppInit --n >> obs.txt 2>> obs.err
	./nexus rInit --n >> obs.txt 2>> obs.err

clean:
	rm -rf nexus nexus-build pools *.err
	rm -rf *-build *build.tmp*
