all:
	rm -f *.err obs.txt
	sed 's/@lang@/py/; s/@Lang@/Py/; s/@ext@/py/' pool.loc.in > pool-py.loc
	sed 's/@lang@/cpp/; s/@Lang@/Cpp/; s/@ext@/hpp/' pool.loc.in > pool-cpp.loc
	sed 's/@lang@/rust/; s/@Lang@/Rust/; s/@ext@/rs/' pool.loc.in > pool-rust.loc
	sed 's/@lang@/r/; s/@Lang@/R/; s/@ext@/R/' pool.loc.in > pool-r.loc
	morloc make -o nexus nexus.loc 2> build.err
	for l in py cpp rust r; do morloc make -o pool-$$l pool-$$l.loc 2>> build.err || exit 1; done
	python3 check.py > obs.txt 2> obs.err

clean:
	rm -rf nexus pool-py* pool-cpp* pool-rust* pool-r* pools __pycache__ *.err *-build *build.tmp*
