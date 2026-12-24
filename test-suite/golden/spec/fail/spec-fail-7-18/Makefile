export MORLOC_CACHE_BASE := $(CURDIR)/cache

all:
	rm -rf cache
	morloc make -o nexus main.loc 2> build.err
	{ for c in pyThread pyThreadPool pyProcess cppThread rustThread rFork rRecord; do \
	  for n in 0 7; do echo "$$c $$n $$(timeout 30 ./nexus $$c $$n 2>> obs.err || echo "exit $$?")"; done; \
	done; \
	for c in "rArgument 0" "rArgument 7" "rWarning 7" "rWarning 9" "cached 0" "cached 0" "cached 7"; do \
	  echo "$$c $$(./nexus $$c 2>> obs.err || echo "exit $$?")"; \
	done; } > obs.txt

clean:
	rm -rf nexus* cache __pycache__ *.err
