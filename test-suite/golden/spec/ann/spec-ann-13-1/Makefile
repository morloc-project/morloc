export MORLOC_CACHE_BASE := $(CURDIR)/cache

define timed
	./nexus $(1) x.pkt >> obs.txt 2> call.err; grep -o compute call.err >> obs.txt; cat call.err >> obs.err
endef

all:
	rm -rf *.err *.pkt obs.txt cache
	mkdir cache
	morloc make -o nexus main.loc 2> build.err
	for f in sumPy sumCpp sumR sumRust nested; do \
	  echo "--- $$f" >> obs.txt; \
	  for xs in '[1,2,3]' '[1,2,3]' '[1,2,4]' '[1,2,3]'; do \
	    ./nexus put x.pkt "$$xs" 2>> obs.err; \
	    ./nexus $$f x.pkt >> obs.txt 2> call.err; grep -o compute call.err >> obs.txt; cat call.err >> obs.err; \
	  done; \
	done
	echo "--- another path" >> obs.txt
	cp x.pkt y.pkt
	./nexus sumPy y.pkt >> obs.txt 2> call.err; grep -o compute call.err >> obs.txt
	echo "--- spoiled" >> obs.txt
	$(call timed,spoiled)
	$(call timed,spoiled)
	echo "--- stream" >> obs.txt
	if ./nexus stream x.pkt >> obs.txt 2>> obs.err; then echo UNEXPECTED >> obs.txt; else echo refused >> obs.txt; fi

clean:
	rm -rf nexus pools __pycache__ cache *.err *.pkt
	rm -rf *-build *build.tmp*
