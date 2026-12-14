MHOME := $${MORLOC_HOME:-$$HOME/.local/share/morloc}
NEXUS := $(MHOME)/bin/morloc-nexus

all:
	rm -f *.err *.pkt obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus -f jsonl bytes '"aGk="' > obs.txt 2>> obs.err
	./nexus -f jsonl bytes '[]' >> obs.txt 2>> obs.err
	./nexus byteLists lines.txt >> obs.txt 2>> obs.err
	./nexus -f jsonl byteLists lines.txt >> obs.txt 2>> obs.err
	./nexus -f jsonl streamBytes >> obs.txt 2>> obs.err
	./nexus -f packet streamBytes > stream.pkt 2>> obs.err
	$(NEXUS) view stream.pkt -f jsonl >> obs.txt 2>> obs.err
	$(NEXUS) view - -f jsonl < stream.pkt >> obs.txt 2>> obs.err
	$(NEXUS) view stream.pkt --pattern '.[0:2]' -f jsonl >> obs.txt 2>> obs.err
	./nexus -f packet bytes '[1,2]' > bytes.pkt 2>> obs.err
	$(NEXUS) view bytes.pkt -f jsonl >> obs.txt 2>> obs.err
	if ./nexus byteLists raw.txt >> obs.txt 2>> obs.err; then echo ACCEPTED >> obs.txt; else echo refused >> obs.txt; fi

clean:
	rm -rf nexus pools __pycache__ *.err *.pkt
	rm -rf *-build *build.tmp*
