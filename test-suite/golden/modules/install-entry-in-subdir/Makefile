REAL_HOME := $(or $(MORLOC_HOME),$(HOME)/.local/share/morloc)
SANDBOX := $(CURDIR)/sandbox
STATE := $(SANDBOX)/state
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(STATE)

all:
	rm -rf obs.txt *.err state sandbox
	mkdir -p $(SANDBOX)/home/bin $(SANDBOX)/home/tmp
	for d in include lib opt runtime lang; do ln -s $(REAL_HOME)/$$d $(SANDBOX)/home/$$d; done
	ln -s $(REAL_HOME)/bin/morloc-nexus $(SANDBOX)/home/bin/morloc-nexus
	$(ENV) morloc make --install -f geom/bench/main.loc 2>> build.err
	$(STATE)/exe/geom.bench/geom.bench bench 4 >> obs.txt 2>> obs.err
	test -f $(STATE)/exe/geom.bench/geom.py && echo "package root mirrored" >> obs.txt
	test -f $(STATE)/exe/geom.bench/bench/main.loc && echo "entry at its position" >> obs.txt

clean:
	rm -rf sandbox state *.err geom/*-build geom/bench/*-build
	rm -rf *-build *build.tmp*
