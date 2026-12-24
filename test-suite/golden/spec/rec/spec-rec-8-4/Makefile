all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in takeSole takeKept takeTwice setBeside setIt passOn nested once lendOpt setNested setNestedOnce overKids; do ./nexus $$f 3 >> obs.txt 2>> obs.err; done
	./nexus whole '{"c":3,"n":4}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
