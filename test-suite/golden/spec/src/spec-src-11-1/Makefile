all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	(./nexus helpers x; ./nexus ops x y; ./nexus state 2; ./nexus classes 5; ./nexus nested 1) >> obs.txt 2>> obs.err
	(./nexus folded 4 -s; ./nexus builtin abc; ./nexus arith 2 3) >> obs.txt 2>> obs.err
	morloc make -o redefined redefined.loc 2>> build.err
	-if ./redefined add 1 2 >> obs.txt 2> redefined.err; then echo UNEXPECTED; else grep -o "redefines R's operator '+'" redefined.err | head -1; fi >> obs.txt
	-if ./nexus missing 1 >> obs.txt 2> missing.err; then echo UNEXPECTED; else grep -o "'b.R' defines no 'absent'" missing.err | head -1; fi >> obs.txt
