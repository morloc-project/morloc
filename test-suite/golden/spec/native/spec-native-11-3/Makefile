all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in back pass get wide unsigned; do for v in 7 5000000000; do ./nexus $$f $$v 2>> obs.err || echo refused; done; done >> obs.txt
	./nexus whole '{"n":1}' >> obs.txt 2>> obs.err
	./nexus rounded 0.1 >> obs.txt 2>> obs.err
	./nexus rounded 1e300 >> obs.txt 2>> obs.err || echo refused >> obs.txt
	./nexus folded --by 3 >> obs.txt 2>> obs.err || echo refused >> obs.txt

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
