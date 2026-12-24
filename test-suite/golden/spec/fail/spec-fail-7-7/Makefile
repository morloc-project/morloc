all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus tryHere 0 || echo "tryHere 0 fails"; \
	  ./nexus armHere 0 false || echo "armHere 0 false fails"; \
	  ./nexus both 0 || echo "both 0 fails"; \
	  ./nexus nested 0 false || echo "nested 0 false fails"; \
	  ./nexus nested 0 true || echo "nested 0 true fails"; \
	  ./nexus loopTry 2 0 || echo "loopTry 2 0 fails"; \
	  ./nexus loopArm 2 0 || echo "loopArm 2 0 fails"; \
	  ./nexus loopOut 0 || echo "loopOut 0 fails"; \
	  ./nexus closed 0 || echo "closed 0 fails"; \
	  ./nexus held 0 || echo "held 0 fails"; \
	  ./nexus tryHere 3 || echo "tryHere 3 fails"; \
	  ./nexus armHere 3 false || echo "armHere 3 false fails"; \
	  ./nexus both 3 || echo "both 3 fails"; \
	  ./nexus nested 3 false || echo "nested 3 false fails"; \
	  ./nexus nested 3 true || echo "nested 3 true fails"; \
	  ./nexus loopTry 2 3 || echo "loopTry 2 3 fails"; \
	  ./nexus loopArm 2 3 || echo "loopArm 2 3 fails"; \
	  ./nexus loopOut 3 || echo "loopOut 3 fails"; \
	  ./nexus closed 3 || echo "closed 3 fails"; \
	  ./nexus held 3 || echo "held 3 fails"; } > obs.txt 2> obs.err
