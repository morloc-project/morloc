all:
	morloc make -o nexus main.loc 2> build.err
	{ for n in 0 5; do for c in guarded chained looped sharedArg tryOutside stepped pyGuarded pyLooped around; do \
	    echo "$$c $$n: $$(./nexus $$c $$n 2>&1 | head -n 1)"; \
	  done; done; } > obs.txt 2> obs.err
