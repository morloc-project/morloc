all:
	for l in py r cpp rust; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust; do \
		echo "--- $$l ---"; \
		for f in save saveMany saveJson write operand tried mixed mixedMany kept; do for c in 20 -300; do \
			echo "$$f $$c: $$(./n$$l $$f $$l-$$f.dat -- $$c || echo failed)"; \
		done; done; \
		./n$$l save $$l.dat 20; ./n$$l load $$l.dat; \
	done) > obs.txt 2> obs.err
