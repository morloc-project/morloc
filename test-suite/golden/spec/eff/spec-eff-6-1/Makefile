all:
	for l in py r cpp rust; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust; do \
		echo "--- $$l ---"; \
		for f in field twice nested listed tried; do for n in 1 5 200; do \
			echo "$$f $$n: $$(./n$$l $$f $$n 2> run.err || echo failed) ran $$(grep -c '^ran$$' run.err)"; \
		done; done; \
	done) > obs.txt 2> obs.err
