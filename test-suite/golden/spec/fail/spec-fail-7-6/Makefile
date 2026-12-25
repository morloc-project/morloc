all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus underLambda 5; ./nexus twoPools 0; ./nexus twoPools 2; ./nexus readAfter 3; } > obs.txt 2> obs.err
	./nexus readAfter 0 >> obs.txt 2> after.err || echo "readAfter 0 fails" >> obs.txt
	grep -o "note: .*" after.err >> obs.txt
