all:
	morloc make -o nexus main.loc 2> build.err
	{ for c in throughLarge throughTwo; do echo "$$c $$(./nexus $$c 1 || echo "run failed")"; done; } > obs.txt 2> obs.err

clean:
	rm -rf nexus* __pycache__ *.err
