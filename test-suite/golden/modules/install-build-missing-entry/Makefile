SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state

all:
	rm -rf obs.txt *.err sandbox
	$(ENV) morloc library add golden github:golden 2>> build.err
	$(ENV) morloc install --no-typecheck ./entrymod 2>> build.err
	rm $(SANDBOX)/state/src/morloc/plane/golden/entrymod/main.loc
	$(ENV) morloc install --build --no-typecheck golden/entrymod > build.out 2> entry.err || echo "install --build failed" >> obs.txt
	grep -c "holds no entry file (main.loc or entrymod.loc)" entry.err >> obs.txt
	grep -c "Compiler bug" entry.err >> obs.txt || true
	cat entry.err >> build.err

clean:
	rm -rf sandbox *.err build.out
	rm -rf *-build *build.tmp*
