all:
	for l in py r cpp rust; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust; do \
		echo "--- $$l ---"; \
		for f in inTry inArm inBoth; do for p in [1,2] [1,200]; do \
			echo "$$f $$p: $$(./n$$l $$f $$p || echo failed)"; \
		done; done; \
		echo "afterEffect: $$(./n$$l afterEffect [1,2] 2>&1 | grep -c '^noted$$')"; \
		echo "letBeforeEffect: $$(./n$$l letBeforeEffect [1,2] 2>&1 | grep -c '^noted$$')"; \
		echo "letBeforeTry: $$(./n$$l letBeforeTry [1,2] || echo failed)"; \
		echo "letInTry: $$(./n$$l letInTry [1,2])"; \
	done) > obs.txt 2> obs.err
