RUN = sh run.sh
DAMAGE = printf x >> $$(ls nexus-build/$(1)/data/*.dat)

# The caches live in the build directory, which each build replaces.
all:
	morloc make -o nexus main.loc 2> build.err
	echo 'levels' > obs.txt
	for l in 0 1 9; do \
	  $(RUN) c$$l $$l py "level $$l run 1"; \
	  $(RUN) c$$l $$l py "level $$l run 2"; \
	  $(RUN) c$$l $$l cpp "level $$l same value"; \
	done >> obs.txt
	$(RUN) c9 0 py 'written at 9, read at 0' >> obs.txt
	$(call DAMAGE,c9)
	$(RUN) c9 0 py 'damaged, same call' >> obs.txt
	$(RUN) c9 0 py 'damaged, same call again' >> obs.txt
	$(RUN) d 1 py 'fresh' >> obs.txt
	$(call DAMAGE,d)
	$(RUN) d 1 cpp 'damaged, other call' >> obs.txt
	$(RUN) d 1 cpp 'damaged, other call again' >> obs.txt
