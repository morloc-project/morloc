ACCEPTED = cppI8 cppI8min cppU64 cppF32 cppInt cppIntMin cppAge rsI8 rsI8min rsU64 rsI64min rsF32 rsInt pyInt rInt rI64 rU64

all:
	rm -rf obs.txt case-*
	. ./run.sh > obs.txt
	morloc make -o dflt dflt.loc 2>&1 | grep -oE 'Got: .*' >> obs.txt || echo "dflt built" >> obs.txt
	morloc make -o accept accept.loc 2> build.err
	for c in $(ACCEPTED); do printf "$$c: " >> obs.txt; ./accept $$c >> obs.txt 2>> obs.err; done
	morloc make -o wide wide.loc 2>> build.err && ./wide ok >> obs.txt 2>> obs.err

clean:
	rm -rf case-* accept wide dflt *.err __pycache__ *-build *build.tmp*
