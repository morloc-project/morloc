all:
	morloc make --debug -o nexus main.loc 2> build.err
	{ for c in inPy inCpp inR; do for n in 0 5; do echo "$$c $$n $$(./nexus $$c $$n)"; done; done; } > obs.txt 2> obs.err

clean:
	rm -rf nexus* __pycache__ *.err
