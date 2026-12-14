STATE := $(CURDIR)/state
REAL := $${MORLOC_STATE:-$${MORLOC_HOME:-$$HOME/.local/share/morloc}}
M := MORLOC_STATE=$(STATE) morloc

all:
	rm -rf obs.txt *.err state ws/user/prog ws/user/prog-build two/prog two/prog-build rtwo/prog rtwo/prog-build
	mkdir -p $(STATE)
	cp $(REAL)/LAYOUT $(STATE)/
	$(M) library add golden github:golden 2>> build.err
	$(M) library add other github:other 2>> build.err
	(cd ws/user && $(M) make -o prog main.loc) 2> setup.err; echo "setup: exit $$?" >> obs.txt
	grep -c "declares a setup script" setup.err >> obs.txt
	$(M) install ./dupa 2>> build.err
	$(M) install ./dupb 2>> build.err
	(cd two && $(M) make -o prog main.loc) 2> lib.err; echo "lib: exit $$?" >> obs.txt
	grep -c "'golden/dupa' and 'golden/dupb' both provide the shared library 'libshared.so'" lib.err >> obs.txt
	$(M) install ./rdupg 2>> build.err
	$(M) install ./rdupo 2>> build.err
	(cd rtwo && $(M) make -o prog main.loc) 2> r.err; echo "r: exit $$?" >> obs.txt
	grep -c "'golden', 'other' each expose an R package named 'rdup'" r.err >> obs.txt
	cat setup.err lib.err r.err >> build.err

clean:
	rm -rf state *.err ws/user/prog ws/user/prog-build two/prog two/prog-build rtwo/prog rtwo/prog-build
	rm -rf *-build *build.tmp*
