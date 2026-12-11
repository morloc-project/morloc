all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus tryCpp 5 >> obs.txt 2>> obs.err
	./nexus tryRust 5 >> obs.txt 2>> obs.err
	./nexus litCpp 5 >> obs.txt 2>> obs.err
	./nexus litRust 5 >> obs.txt 2>> obs.err
	./nexus condCpp 5 >> obs.txt 2>> obs.err
	./nexus condRust 5 >> obs.txt 2>> obs.err
	grep -cE 'MlcTake::take_with\(|::unfield\(' nexus-build/pools/rust/src/main.rs >> obs.txt || true
	grep -cE "= mlc::take_field(_release)?\(std::get<" nexus-build/pools/cpp/pool.cpp >> obs.txt || true

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
