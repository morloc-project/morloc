SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state
MANIFEST := $(SANDBOX)/state/exe/oldprog/oldprog-build/manifest.json

all:
	rm -rf obs.txt *.err sandbox
	mkdir -p $(dir $(MANIFEST))
	echo '{"pools":[{"sources":[{"path":"/nonexistent/lib.py"}]}]}' > $(MANIFEST)
	$(ENV) morloc install --no-typecheck ./plain 2>> build.err
	$(ENV) morloc install --force --no-typecheck ./plain 2> force.err && echo "forced install succeeded" >> obs.txt
	grep -c "cannot read the manifest of installed program 'oldprog'" force.err >> obs.txt
	cat force.err >> build.err

clean:
	rm -rf sandbox *.err
	rm -rf *-build *build.tmp*
