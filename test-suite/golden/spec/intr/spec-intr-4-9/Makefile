all:
	rm -f *.err obs.txt foo.dat
	morloc make -o nexus main.loc 2> build.err
	for f in schemaPy schemaNexus; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f 1 >> obs.txt 2>> obs.err || echo failed >> obs.txt; \
	done
	./nexus saveFoo 1 > /dev/null 2>> obs.err
	./nexus fileSchema >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err foo.dat
	rm -rf *-build *build.tmp*
