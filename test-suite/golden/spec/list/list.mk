.DEFAULT_GOAL := all
SRC := $(abspath $(dir $(lastword $(MAKEFILE_LIST))))/spec-list-2-1
REAL_HOME := $(or $(MORLOC_HOME),$(HOME)/.local/share/morloc)
REAL := $${MORLOC_STATE:-$${MORLOC_HOME:-$$HOME/.local/share/morloc}}
SANDBOX := $(CURDIR)/sandbox
STATE := $(SANDBOX)/state
M := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(STATE) morloc

setup:
	rm -rf obs.txt *.err *.out sandbox
	mkdir -p $(SANDBOX)/home/bin $(SANDBOX)/home/tmp $(STATE)
	for d in include lib opt runtime lang; do ln -s $(REAL_HOME)/$$d $(SANDBOX)/home/$$d; done
	ln -s $(REAL_HOME)/bin/morloc-nexus $(SANDBOX)/home/bin/morloc-nexus
	cp $(REAL)/LAYOUT $(STATE)/
	$(M) library add golden github:golden 2>> build.err
	$(M) install --no-typecheck $(SRC)/shapes 2>> build.err
	$(M) install --no-typecheck $(SRC)/shapes-py 2>> build.err

clean:
	rm -rf sandbox *.err *.out app/app app/app-build app/__pycache__
	rm -rf *-build *build.tmp*
