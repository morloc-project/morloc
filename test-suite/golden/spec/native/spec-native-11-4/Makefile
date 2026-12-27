INTS = string vector optional sign width default template last

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in $(INTS); do for x in 7 -7 5000000000; do \
	  printf '%s %s: ' $$f "$$x" >> obs.txt; ./nexus $$f -- $$x >> obs.txt 2>> obs.err || echo refused >> obs.txt; \
	done; done
	for x in 9007199254740992 9007199254740993; do \
	  printf 'floating %s: ' $$x >> obs.txt; ./nexus floating $$x >> obs.txt 2>> obs.err || echo refused >> obs.txt; \
	done

clean:
	rm -rf nexus pools *.err
	rm -rf *-build *build.tmp*
