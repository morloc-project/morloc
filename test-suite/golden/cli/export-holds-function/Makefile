all:
	rm -f *.err obs.txt
	morloc make -o mk mk.loc 2> mk.err && echo "BUILT mk" >> obs.txt || true
	grep -o "Cannot generate a CLI subcommand for .[a-zA-Z]*." mk.err >> obs.txt || true
	morloc make -o mkrec mkrec.loc 2> mkrec.err && echo "BUILT mkrec" >> obs.txt || true
	grep -o "Cannot generate a CLI subcommand for .[a-zA-Z]*." mkrec.err >> obs.txt || true
	morloc make -o user user.loc 2> user.err && echo "BUILT user" >> obs.txt || true
	grep -o "Cannot generate a CLI subcommand for .[a-zA-Z]*." user.err >> obs.txt || true
	morloc make -o mkp mkp.loc 2> mkp.err && echo "BUILT mkp" >> obs.txt || true
	grep -o "Cannot generate a CLI subcommand for .[a-zA-Z]*." mkp.err >> obs.txt || true
	morloc make -o box box.loc 2> box.err && echo "BUILT box" >> obs.txt || true
	grep -o "Cannot generate a CLI subcommand for .[a-zA-Z]*." box.err >> obs.txt || true

clean:
	rm -rf mk mkrec user mkp box pools *err __pycache__
	rm -rf *-build *build.tmp*
