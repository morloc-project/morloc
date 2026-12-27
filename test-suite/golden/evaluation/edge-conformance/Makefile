all:
	rm -f *.err obs.txt
	sed 's/@lang@/py/; s/@Lang@/Py/; s/@ext@/py/' template.loc.in > in-py.loc
	sed 's/@lang@/cpp/; s/@Lang@/Cpp/; s/@ext@/hpp/' template.loc.in > in-cpp.loc
	sed 's/@lang@/rust/; s/@Lang@/Rust/; s/@ext@/rs/' template.loc.in > in-rust.loc
	sed 's/@lang@/r/; s/@Lang@/R/; s/@ext@/R/' template.loc.in > in-r.loc
	morloc make -o pure pure.loc 2> build.err
	for l in py cpp rust r; do morloc make -o in-$$l in-$$l.loc 2>> build.err || exit 1; done
	python3 check.py > obs.txt 2> obs.err

clean:
	rm -rf pure in-py* in-cpp* in-rust* in-r* pools __pycache__ *.err *-build *build.tmp*
