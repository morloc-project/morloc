all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus letArm 0 false || echo "letArm 0 false fails"; \
	  ./nexus letArm 3 false || echo "letArm 3 false fails"; \
	  ./nexus letArm 3 true || echo "letArm 3 true fails"; \
	  ./nexus letInArm 0 false || echo "letInArm 0 false fails"; \
	  ./nexus whereArm 0 false || echo "whereArm 0 false fails"; \
	  ./nexus whereArm 0 true || echo "whereArm 0 true fails"; \
	  ./nexus whereTry 0 || echo "whereTry 0 fails"; \
	  ./nexus whereTry 3 || echo "whereTry 3 fails"; } > obs.txt 2> obs.err
	./nexus letTryArm 0 false >> obs.txt 2> try.err
	grep -o "note: .*" try.err >> obs.txt || echo "not run" >> obs.txt
