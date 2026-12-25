all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for x in 12 no; do for f in parse orZero size words native chain; do ./nexus $$f $$x >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt; done; done
	./nexus each '["1","no"]' >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt
	./nexus moved 3 >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt
	./nexus check 1 >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt
	./nexus check 0 >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt
	./nexus readIt absent >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt
	printf hi > in.err; ./nexus readIt in.err >> obs.txt 2>> obs.err || tail -n 1 obs.err >> obs.txt

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
