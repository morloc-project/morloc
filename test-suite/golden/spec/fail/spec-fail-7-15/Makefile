all:
	morloc make -o nexus main.loc 2> build.err
	{ for n in 5 0; do for c in argument twoInputs partial nested mapped returned argumentR argumentCpp; do \
	    echo "$$c $$n: $$(./nexus $$c $$n 2>&1 | grep -v '^mk$$')"; \
	  done; done; \
	  echo "calls: $$(./nexus once 5 2>&1 | grep -c '^mk$$')"; } > obs.txt 2> obs.err
