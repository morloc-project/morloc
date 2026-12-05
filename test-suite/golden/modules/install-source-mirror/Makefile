REAL_HOME := $(or $(MORLOC_HOME),$(HOME)/.local/share/morloc)
SANDBOX := $(CURDIR)/sandbox
STATE := $(SANDBOX)/state
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(STATE)

all:
	rm -rf obs.txt *.err state sandbox
	mkdir -p $(SANDBOX)/home/bin $(SANDBOX)/home/tmp
	for d in include lib opt runtime lang; do ln -s $(REAL_HOME)/$$d $(SANDBOX)/home/$$d; done
	ln -s $(REAL_HOME)/bin/morloc-nexus $(SANDBOX)/home/bin/morloc-nexus
	$(ENV) morloc make --install -f mirrorprog/main.loc 2>> build.err
	$(STATE)/exe/mirrorprog/mirrorprog same 5 >> obs.txt 2>> obs.err
	cat $(STATE)/exe/mirrorprog/data/note.txt >> obs.txt
	test -f $(STATE)/exe/mirrorprog/main.loc && echo "main.loc at mirror root" >> obs.txt
	test ! -e $(STATE)/exe/mirrorprog/other && echo "sibling not mirrored" >> obs.txt
	test ! -e $(STATE)/exe/mirrorprog/mirrorprog/main.loc && echo "package not nested" >> obs.txt
	test -f $(SANDBOX)/home/bin/mirrorprog && echo "launcher in the sandbox home" >> obs.txt

clean:
	rm -rf sandbox state *.err mirrorprog/*-build
	rm -rf *-build *build.tmp*
