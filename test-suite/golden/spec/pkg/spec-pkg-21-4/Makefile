STATE := $(CURDIR)/state
REAL := $${MORLOC_STATE:-$${MORLOC_HOME:-$$HOME/.local/share/morloc}}
M := https_proxy=http://127.0.0.1:9 HTTPS_PROXY=http://127.0.0.1:9 MORLOC_STATE=$(STATE) morloc

all:
	rm -rf obs.txt *.err state tpkg/test/test tpkg/test/test-build
	mkdir -p $(STATE)
	cp $(REAL)/LAYOUT $(STATE)/
	(cd tpkg/test && $(M) make --install -o test main.loc) 2> suite.err; echo "make: exit $$?" >> obs.txt
	grep -q "github:bob/mock@hash:0123456789abcdef0123456789abcdef01234567" suite.err && echo "fetched at the test-deps pin" >> obs.txt || echo "UNEXPECTED: not fetched at the test-deps pin" >> obs.txt
	grep -q "has no recorded origin" suite.err && echo "UNEXPECTED: refused for want of an origin" >> obs.txt || echo OK >> obs.txt
	cat suite.err >> build.err

clean:
	rm -rf state *.err tpkg/test/test tpkg/test/test-build
	rm -rf *-build *build.tmp*
