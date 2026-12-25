export PATH := $(CURDIR)/mock-bin:$(PATH)
export MOCK_SLURM_DIR := $(CURDIR)/slurm
export MORLOC_CACHE_BASE := $(CURDIR)/cache

all:
	rm -rf *.err obs.txt slurm cache
	morloc make --slurm -o nexus main.loc 2> build.err
	for c in fromPy fromCpp fromR fromRust; do \
	  for n in 0 1 5; do echo "$$c $$n $$(timeout 120 ./nexus $$c $$n 2>&1 | grep -E -o 'run failed$$|cannot send|"[a-z]+"' | tr '\n' ' ')"; done; \
	done > obs.txt

clean:
	rm -rf nexus* __pycache__ slurm cache *.err
