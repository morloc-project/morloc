all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus viaMap 1000 >> obs.txt 2>> obs.err
	grep -c 'dyn Fn' nexus-build/pools/rust/src/main.rs >> obs.txt || true
	# A `data` node's own constructor is not a closure.
	grep -v 'pub fn new(v: T) -> Self' nexus-build/pools/rust/src/main.rs | grep -cE 'rustmorloc::(local|crossing)[0-9]|Arc::new' >> obs.txt || true

clean:
	rm -rf nexus pools __pycache__ *.err *.manifest
	rm -rf *-build *build.tmp*
