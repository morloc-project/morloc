SHARED = loadArg loadNamed saveArg readArg tried ownFailure
NATIVE = nativeArg held

all:
	for l in py r cpp rust nexus; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust nexus; do \
		echo "--- $$l ---"; \
		if [ $$l = nexus ]; then fs='$(SHARED)'; else fs='$(SHARED) $(NATIVE)'; fi; \
		for f in $$fs; do for b in true false; do \
			echo "$$f $$b: $$(./n$$l $$f $$b || echo failed)"; \
		done; done; \
	done) > obs.txt 2> obs.err
