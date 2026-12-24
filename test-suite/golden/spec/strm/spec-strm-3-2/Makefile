all:
	for l in py r cpp rust; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	(for l in py r cpp rust; do \
		echo "--- $$l ---"; \
		./n$$l put $$l.dat || echo "put failed"; \
		./n$$l putRows $$l-rows.dat || echo "putRows failed"; \
		for i in 0 1; do for f in at inArm; do \
			echo "$$f $$i: $$(./n$$l $$f $$i $$l.dat || echo failed)"; \
		done; done; \
		echo "inArm 5: $$(./n$$l inArm 5 $$l.dat || echo failed)"; \
		for f in slice stepped; do echo "$$f: $$(./n$$l $$f $$l.dat || echo failed)"; done; \
		for f in rowAt rowField; do echo "$$f: $$(./n$$l $$f 1 $$l-rows.dat || echo failed)"; done; \
		echo "allFields: $$(./n$$l allFields $$l-rows.dat || echo failed)"; \
	done) > obs.txt 2> obs.err
