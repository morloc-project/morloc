SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state

all:
	rm -rf obs.txt *.err sandbox
	$(ENV) morloc install --no-typecheck ./v1/rbmod 2>> build.err
	rm $(SANDBOX)/state/src/morloc/plane/golden/rbmod/x.py
	$(ENV) morloc install --force --no-typecheck ./v2/rbmod 2> rollback.err || echo "forced install failed" >> obs.txt
	grep -c "exposed files were not restored" rollback.err >> obs.txt
	cat rollback.err >> build.err

clean:
	rm -rf sandbox *.err
	rm -rf *-build *build.tmp*
