REAL_HOME := $(or $(MORLOC_HOME),$(HOME)/.local/share/morloc)
SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state

all:
	rm -rf obs.txt *.err sandbox
	mkdir -p $(SANDBOX)/home/bin $(SANDBOX)/home/tmp
	for d in include lib opt runtime lang; do ln -s $(REAL_HOME)/$$d $(SANDBOX)/home/$$d; done
	ln -s $(REAL_HOME)/bin/morloc-nexus $(SANDBOX)/home/bin/morloc-nexus
	cd work && $(ENV) morloc make --install --offline ../proj/main.loc 2>> ../build.err || echo "install refused" >> ../obs.txt
	grep -c "lie outside the package root" build.err >> obs.txt
	test -e $(SANDBOX)/home/bin/main || echo "no launcher" >> obs.txt

clean:
	rm -rf sandbox *.err
	rm -rf work/*-build work/*build.tmp*
