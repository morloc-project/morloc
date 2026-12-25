MHOME := $${MORLOC_HOME:-$$HOME/.local/share/morloc}
HOOK := env -u _MORLOC_STRICT_CONDA CONDA_PREFIX=$(CURDIR)/prefix _MORLOC_ENV=golden _MORLOC_ENV_CONTRACT=1 _MORLOC_BUILD_HOOK=$(CURDIR)/hook.sh HOOK_LOG=$(CURDIR)/hook.log HOOK_LOCK=$(CURDIR)/hook.lock

all:
	-$(HOOK) morloc uninstall local/hooklib > /dev/null 2>&1
	rm -f obs.txt hook.log
	mkdir -p prefix
	echo "--- make ---" >> obs.txt
	$(HOOK) morloc make -o hookprog hookprog.loc 2>> build.err
	./hookprog add 1 2 >> obs.txt 2>> obs.err
	test -e hookprog-build/.morloc-snapshot.json && echo SNAPSHOT_LEFT >> obs.txt || true
	test -e hookprog-build/.morloc-lang-support.json && echo LANG_SUPPORT_LEFT >> obs.txt || true
	echo "--- a hook before the protocol, refused ---" >> obs.txt
	$(HOOK) HOOK_LEGACY=1 morloc make -o hooklegacy hookprog.loc 2> legacy.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "Upgrade mim" legacy.err && echo REFUSED) >> obs.txt
	test -e hooklegacy && echo LEGACY_BUILT >> obs.txt || true
	$(HOOK) HOOK_LEGACY=1 morloc make --register -o hookold hookprog.loc 2> legacy.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "Upgrade mim" legacy.err && echo REFUSED) >> obs.txt
	echo "--- make --register, refused outside ---" >> obs.txt
	env -u _MORLOC_ENV -u _MORLOC_BUILD_HOOK morloc make --register -o hookout hookprog.loc 2> outside.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "is not set" outside.err && echo REFUSED) >> obs.txt
	echo "--- make --register ---" >> obs.txt
	$(HOOK) morloc make --register -o hookreg hookprog.loc 2>> build.err
	./hookreg add 2 2 >> obs.txt 2>> obs.err
	test -f hookreg-build/.morloc-registration.json && echo proof >> obs.txt
	echo "--- make --register, refused at publish, leaves nothing ---" >> obs.txt
	$(HOOK) HOOK_FAIL=publish-check morloc make --register -o hookfail hookprog.loc 2> fail.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "refused by the fake hook" fail.err && echo REFUSED) >> obs.txt
	test -e hookfail && echo FAIL_BUILT >> obs.txt || true
	ls -d hookfail* 2>/dev/null | sed 's/^/LEFT: /' >> obs.txt || true
	echo "--- unregister ---" >> obs.txt
	$(HOOK) morloc unregister hookprog 2>> build.err && echo unregistered >> obs.txt
	$(HOOK) morloc unregister --all 2>> build.err && echo unregistered-all >> obs.txt
	$(HOOK) morloc unregister 2> unreg.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "or pass --all" unreg.err && echo REFUSED) >> obs.txt
	echo "--- make --install ---" >> obs.txt
	$(HOOK) morloc make --install -f hookprog.loc 2>> build.err
	$(MHOME)/bin/hookprog add 3 4 >> obs.txt 2>> obs.err
	test -f "$$(sed -n 's|^# morloc-manifest: \(.*\)/hookprog-build/manifest.json$$|\1|p' $(MHOME)/bin/hookprog)/.morloc-registration.json" && echo proof >> obs.txt
	echo "--- make --install main.loc ---" >> obs.txt
	cd pkg && $(HOOK) morloc make --install -f main.loc 2>> ../build.err
	$(MHOME)/bin/hookpkg sub 9 4 >> obs.txt 2>> obs.err
	echo "--- uninstall ---" >> obs.txt
	env -u _MORLOC_ENV morloc uninstall hookprog 2> outside-uninstall.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "inside that environment" outside-uninstall.err && echo REFUSED) >> obs.txt
	test -e $(MHOME)/bin/hookprog && echo kept >> obs.txt
	$(HOOK) morloc uninstall hookprog 2>> build.err
	test -e $(MHOME)/bin/hookprog && echo LEFT >> obs.txt || echo gone >> obs.txt
	echo "--- install a library ---" >> obs.txt
	$(HOOK) morloc install --no-typecheck ./lib/hooklib 2>> build.err && echo installed >> obs.txt
	env -u _MORLOC_ENV morloc uninstall local/hooklib 2> lib-outside.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "inside that environment" lib-outside.err && echo REFUSED) >> obs.txt
	$(HOOK) HOOK_FAIL=remove morloc uninstall local/hooklib 2> lib-uninstall.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "kept module" lib-uninstall.err && echo REFUSED) >> obs.txt
	$(HOOK) morloc uninstall local/hooklib 2>> build.err && echo uninstalled >> obs.txt
	echo "--- hook.log ---" >> obs.txt
	cat hook.log >> obs.txt

clean:
	$(HOOK) morloc uninstall hookprog
	$(HOOK) morloc uninstall hookpkg
	$(HOOK) morloc uninstall local/hooklib
	rm -f hookprog hookreg hooklegacy hookold hookout hookfail hook.log *.err
	rm -rf *-build *build.tmp* prefix hook.lock
