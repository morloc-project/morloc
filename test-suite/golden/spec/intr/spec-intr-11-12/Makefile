N = 8000000
RUN = MORLOC_SHM_STATS_PATH

all:
	: > obs.txt
	rm -f *.err peak-*
	morloc make -o nexus main.loc 2> build.err
	for f in tup rec opt many arm pairs rope; do \
	  for b in false true; do \
	    $(RUN)=$$PWD/peak-$$f ./nexus $$f $(N) $$b >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt; \
	    [ $$b = true ] || echo "$$f in-place=$$([ $$(cat peak-$$f) -lt $(N) ] && echo yes || echo "no ($$(cat peak-$$f))")" >> obs.txt; \
	  done; \
	done

clean:
	rm -rf nexus pools __pycache__ *.err peak-*
	rm -rf *-build *build.tmp*
