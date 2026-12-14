SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state
M := $(SANDBOX)/state/modules

all:
	rm -rf obs.txt *.err sandbox
	$(ENV) morloc install --no-typecheck ./v1/rbmod 2>> build.err
	$(ENV) morloc install --force --no-typecheck ./v2/rbmod 2>> build.err || echo "forced install failed" >> obs.txt
	cat $(M)/python/mlc_lib/golden/rbmod/x.py >> obs.txt
	cat $(M)/include/golden/rbmod/built.hpp >> obs.txt
	cat $(M)/lib/golden/rbmod/libbuilt.so >> obs.txt
	ls $(M)/include/golden >> obs.txt
	ls $(M)/lib/golden >> obs.txt
	$(ENV) morloc install --force --no-typecheck ./v1/rbmod 2>> build.err
	ls $(M)/include/golden >> obs.txt
	ls $(M)/lib/golden >> obs.txt

clean:
	rm -rf sandbox *.err
	rm -rf *-build *build.tmp*
