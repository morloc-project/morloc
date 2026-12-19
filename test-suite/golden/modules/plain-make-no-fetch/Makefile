STATE := $(CURDIR)/state
REAL := $${MORLOC_STATE:-$${MORLOC_HOME:-$$HOME/.local/share/morloc}}
M := https_proxy=http://127.0.0.1:9 HTTPS_PROXY=http://127.0.0.1:9 MORLOC_STATE=$(STATE) morloc

all:
	rm -rf obs.txt *.err state
	mkdir -p $(STATE)
	cp $(REAL)/LAYOUT $(STATE)/
	$(M) make -o plain main.loc 2> plain.err && echo UNEXPECTED_SUCCESS >> obs.txt || echo "plain: refused" >> obs.txt
	grep -q "build with --register or --install" plain.err && echo "plain: names the remedy" >> obs.txt
	grep -q "Auto-installing" plain.err && echo "UNEXPECTED: plain fetched" >> obs.txt || echo "plain: no fetch" >> obs.txt
	$(M) make --install -o inst main.loc 2> install.err; grep -q "Auto-installing missing dependency" install.err && echo "install: fetches" >> obs.txt
	cat plain.err install.err >> build.err

clean:
	rm -rf state *.err inst plain
	rm -rf *-build *build.tmp*
