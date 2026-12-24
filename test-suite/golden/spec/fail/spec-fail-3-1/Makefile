FORMS = inlineArg nativeArg letArg whereArg condArg fnArg fnLetDo held nested constant partialArg once atCall plain throwAtTry returned unitArg recursive
CROSS = tryPyRunCpp tryCppRunPy remoteArg

all:
	for l in py r cpp rust cross; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust; do \
		echo "--- $$l ---"; \
		for f in $(FORMS); do for n in 0 9; do \
			echo "$$f $$n: $$(./n$$l $$f $$n || echo failed)"; \
		done; done; \
		echo "work runs: $$(./n$$l once 1 2>&1 >/dev/null | grep -c '^work$$')"; \
	done; \
	echo "--- cross ---"; \
	for f in $(CROSS); do for n in 0 9; do \
		echo "$$f $$n: $$(./ncross $$f $$n || echo failed)"; \
	done; done) > obs.txt 2> obs.err
