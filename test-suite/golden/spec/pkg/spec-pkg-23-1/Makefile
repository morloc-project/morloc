REAL_HOME := $(or $(MORLOC_HOME),$(HOME)/.local/share/morloc)
REAL := $${MORLOC_STATE:-$${MORLOC_HOME:-$$HOME/.local/share/morloc}}
SANDBOX := $(CURDIR)/sandbox
STATE := $(SANDBOX)/state
M := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(STATE) morloc

all:
	rm -rf obs.txt *.err sandbox ws/use/prog ws/use/prog-build lone/lone lone/lone-build
	mkdir -p $(SANDBOX)/home/bin $(SANDBOX)/home/tmp $(STATE)
	for d in include lib opt runtime lang; do ln -s $(REAL_HOME)/$$d $(SANDBOX)/home/$$d; done
	ln -s $(REAL_HOME)/bin/morloc-nexus $(SANDBOX)/home/bin/morloc-nexus
	cp $(REAL)/LAYOUT $(STATE)/
	$(M) library add golden github:golden 2>> build.err
	$(M) install ./stale/hdr 2>> build.err
	cd ws/use && $(M) make -o prog main.loc 2>> ../../build.err
	ws/use/prog fromCpp 1 >> obs.txt 2>> obs.err
	ws/use/prog fromPy 1 >> obs.txt 2>> obs.err
	test -L ws/use/prog-build/expose/include/golden/use/use.hpp && echo "own header linked" >> obs.txt
	cd ws/use && MORLOC_WORKSPACE=off $(M) make -o prog main.loc 2>> ../../build.err
	ws/use/prog fromCpp 1 >> obs.txt 2>> obs.err
	ws/use/prog fromPy 1 >> obs.txt 2>> obs.err
	cd ws/use && $(M) make --install main.loc 2>> ../../build.err
	$(SANDBOX)/home/bin/use fromCpp 1 >> obs.txt 2>> obs.err
	f=$(STATE)/exe/use/use-build/expose/include/golden/use/use.hpp; test -f $$f && ! test -L $$f && echo "own header copied" >> obs.txt
	(cd lone && $(M) make -o lone main.loc) 2> lone.err; echo "lone: exit $$?" >> obs.txt
	grep -cE "golden/hdr/hdr.hpp(: No such file|' file not found)" lone.err >> obs.txt
	cat lone.err >> build.err

clean:
	rm -rf sandbox *.err ws/use/prog ws/use/prog-build ws/use/__pycache__ lone/lone lone/lone-build
	rm -rf *-build *build.tmp*
