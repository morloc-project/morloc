all:
	for l in py r cpp rust nx; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust; do \
		echo "--- $$l ---"; \
		for f in atCall inTry viaLet viaTwo coerced coercedVar labeled wrapped staged inTuple literal partial passed once both pureArg letThenTry; do for n in 1 5 200; do \
			echo "$$f $$n: $$(./n$$l $$f $$n || echo failed)"; \
		done; done; \
		./n$$l once 5 2>&1 >/dev/null | grep -c '^look$$'; \
		./n$$l prefix 5 2>&1 >/dev/null | grep -c '^look$$'; \
		./n$$l prefix 5; \
	done; \
	echo "--- nx ---"; \
	for f in viaLet viaOperand nested viaCoercion picked; do for b in true false; do echo "$$f $$b: $$(./nnx $$f $$b || echo failed)"; done; done) > obs.txt 2> obs.err
