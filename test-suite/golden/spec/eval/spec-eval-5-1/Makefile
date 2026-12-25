all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus unusedLet 0 || echo "unusedLet 0 fails"; \
	  ./nexus unusedLet 1 || echo "unusedLet 1 fails"; \
	  ./nexus unusedDoLet 0 || echo "unusedDoLet 0 fails"; \
	  ./nexus unusedDoLet 1 || echo "unusedDoLet 1 fails"; \
	  ./nexus unusedWhere 0 || echo "unusedWhere 0 fails"; } > obs.txt 2> obs.err
