all:
	rm -f *.err obs.txt
	timeout 30s morloc make -o nexus main.loc 2> build.err; echo "exit: $$?" > obs.txt
	./nexus f '{"x":1,"kids":[{"x":{"x":2,"kids":[]},"kids":[]}]}' >> obs.txt 2> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
