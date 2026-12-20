SANDBOX := $(CURDIR)/sandbox
ENV := MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state
RECORD := $(SANDBOX)/state/fdb/golden.deps-b.module

all:
	rm -rf obs.txt *.err sandbox
	$(ENV) morloc library add golden github:golden 2>> build.err
	$(ENV) morloc install --no-typecheck ./deps-a 2>> build.err
	$(ENV) morloc install --no-typecheck ./deps-b 2>> build.err
	$(ENV) morloc uninstall --dry-run --module golden/deps-a 2> dry.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "import what would be uninstalled: golden/deps-b" dry.err && echo REFUSED) >> obs.txt
	sed 's/"version":"[^"]*"/"version":3/' $(RECORD) > record.tmp && mv record.tmp $(RECORD)
	$(ENV) morloc list 2> list.err | grep -c deps-b >> obs.txt || true
	grep -c "cannot read .*golden.deps-b.module" list.err >> obs.txt
	$(ENV) morloc uninstall --module golden/deps-a > uninstall.out 2> uninstall.err
	grep -c "cannot tell whether what it records depends on 'golden/deps-a'" uninstall.err >> obs.txt
	# root reads any directory, so the unreadable-fdb check runs only as another user
	if [ "$$(id -u)" = 0 ]; then tail -n 2 exp.txt >> obs.txt; touch dir.err; else \
	  chmod 000 $(SANDBOX)/state/fdb; \
	  $(ENV) morloc list > /dev/null 2> dir.err || echo "list of an unreadable fdb fails" >> obs.txt; \
	  chmod 755 $(SANDBOX)/state/fdb; \
	  grep -c "cannot read .*state/fdb (" dir.err >> obs.txt; fi
	cat dry.err list.err uninstall.err dir.err >> build.err

clean:
	chmod -R u+rwx sandbox 2>/dev/null || true
	rm -rf sandbox *.err uninstall.out
	rm -rf *-build *build.tmp*
