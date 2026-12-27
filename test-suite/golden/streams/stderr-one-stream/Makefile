MHOME := $${MORLOC_HOME:-$$HOME/.local/share/morloc}
NEXUS := $(MHOME)/bin/morloc-nexus

all:
	rm -f *.err *.pkt obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus -f packet @ one 2> one.pkt >> obs.txt
	$(NEXUS) view one.pkt -f json >> obs.txt 2>> obs.err
	for c in inPool twoPools; do \
	  if ./nexus -f packet @ $$c 2> $$c.pkt > /dev/null; then echo "UNEXPECTED $$c" >> obs.txt; else echo "refused $$c" >> obs.txt; fi; \
	  grep -aoF "has already written its one stderr stream" $$c.pkt | head -n 1 >> obs.txt; \
	done

clean:
	rm -rf nexus pools __pycache__ *.err *.pkt
	rm -rf *-build *build.tmp*
