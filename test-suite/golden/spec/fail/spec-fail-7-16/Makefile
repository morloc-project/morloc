all:
	morloc make -o nexus main.loc 2> build.err
	{ for c in inPy inPyBare inCpp inR inRust; do \
	  for n in 0 1 5; do echo "$$c $$n $$(./nexus $$c $$n 2>&1 | grep -E -o 'run failed|cannot send|^[-0-9].*' | tr '\n' ' ')"; done; \
	done; for n in 0 5; do echo "caughtSave $$n $$(./nexus caughtSave $$n)"; done; } > obs.txt 2> obs.err

clean:
	rm -rf nexus* out.json build.err __pycache__
