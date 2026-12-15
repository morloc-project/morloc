all:
	: > obs.txt
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus countAcc --n >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nullAcc --n >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
