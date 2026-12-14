REAL_HOME := $(or $(MORLOC_HOME),$(HOME)/.local/share/morloc)
SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state

all:
	rm -rf obs.txt *.err sandbox
	mkdir -p $(SANDBOX)/home/bin $(SANDBOX)/home/tmp
	for d in include lib opt runtime lang; do ln -s $(REAL_HOME)/$$d $(SANDBOX)/home/$$d; done
	ln -s $(REAL_HOME)/bin/morloc-nexus $(SANDBOX)/home/bin/morloc-nexus
	$(ENV) morloc library add golden github:golden 2>> build.err
	$(ENV) morloc install --no-typecheck ./inclib 2>> build.err
	$(ENV) morloc make --install -f prog/main.loc 2>> build.err
	$(SANDBOX)/home/bin/incprog go 21 >> obs.txt 2>> obs.err

clean:
	rm -rf sandbox *.err
	rm -rf *-build *build.tmp*
