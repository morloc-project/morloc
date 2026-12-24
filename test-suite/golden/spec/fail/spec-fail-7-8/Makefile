all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus there 0 || echo "there 0 fails"; \
	  ./nexus there 3 || echo "there 3 fails"; \
	  ./nexus param 1180591620717411303424 || echo "param 1180591620717411303424 fails"; \
	  ./nexus param 3 || echo "param 3 fails"; \
	  ./nexus twice 0 || echo "twice 0 fails"; \
	  ./nexus twice 3 || echo "twice 3 fails"; \
	  ./nexus arm 0 false || echo "arm 0 false fails"; \
	  ./nexus arm 0 true || echo "arm 0 true fails"; \
	  ./nexus arm 3 true || echo "arm 3 true fails"; \
	  ./nexus afterRead 0 true || echo "afterRead 0 true fails"; \
	  ./nexus afterRead 0 false || echo "afterRead 0 false fails"; \
	  ./nexus afterRead 3 false || echo "afterRead 3 false fails"; \
	  ./nexus looped 2 3 || echo "looped 2 3 fails"; \
	  ./nexus closed 3 || echo "closed 3 fails"; \
	  ./nexus held 3 || echo "held 3 fails"; \
	  ./nexus listed 0 || echo "listed 0 fails"; \
	  ./nexus listed 3 || echo "listed 3 fails"; } > obs.txt 2> obs.err
