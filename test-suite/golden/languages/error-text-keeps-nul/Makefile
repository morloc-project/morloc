all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus boomy 17 > obs.err 2>&1 || true
	grep -o 'bad.0record 17' obs.err > obs.txt

clean:
	rm -rf nexus pools *err *-build *build.tmp*
