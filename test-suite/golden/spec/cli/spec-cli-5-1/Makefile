MHOME := $${MORLOC_HOME:-$$HOME/.local/share/morloc}
NEXUS := $(MHOME)/bin/morloc-nexus

all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus -f raw bytes '[104,105,0,10]' 2>> obs.err | od -An -v -tx1 | awk 'NF{$$1=$$1; print}' >> obs.txt
	./nexus -f raw fixed '[104,105,10]' 2>> obs.err | od -An -v -tx1 | awk 'NF{$$1=$$1; print}' >> obs.txt
	./nexus -f raw dna GATTACA 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus -f raw maybeDna GAT 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus -f raw maybeDna null 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus --keep-null -f raw maybeDna null 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus -f raw text "$$(printf 'h\303\251')" 2>> obs.err | od -An -v -tx1 | awk 'NF{$$1=$$1; print}' >> obs.txt
	./nexus -f raw shorts '[1,-1,256]' 2>> obs.err | od -An -v -tx1 | awk 'NF{$$1=$$1; print}' >> obs.txt
	./nexus -f raw maybeWords '[1,4294967295]' 2>> obs.err | od -An -v -tx1 | awk 'NF{$$1=$$1; print}' >> obs.txt
	./nexus -f raw maybeWords null 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus -f raw ints '[1,2]' 2>> obs.err >> obs.txt || echo "[Int] refused" >> obs.txt
	./nexus -f raw reals '[1.5]' 2>> obs.err >> obs.txt || echo "[F64] refused" >> obs.txt
	./nexus streamed 1 2>> obs.err >> obs.txt
	./nexus -f raw streamed 1 2>> obs.err >> obs.txt || echo "stream refused" >> obs.txt
	./nexus -f raw streamed 1 --all 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus -f raw streamed 1 --all=all.out --no-stdout 2>> obs.err && cat all.out >> obs.txt; echo "|" >> obs.txt
	./nexus -f raw streamed 1 --all=all.out 2>> obs.err >> obs.txt || echo "tee of a stream refused" >> obs.txt
	./nexus -f packet nested '[[65,66],[67]]' > nested.packet 2>> obs.err
	$(NEXUS) view nested.packet -f raw 2>> obs.err >> obs.txt || echo "view [[U8]] refused" >> obs.txt
	$(NEXUS) view nested.packet --pattern '.[0]' -f raw 2>> obs.err >> obs.txt; echo "|" >> obs.txt
	./nexus -f packet streamed 1 > stream.packet 2>> obs.err
	$(NEXUS) view stream.packet -f raw 2>> obs.err >> obs.txt; echo "|" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -f all.out nested.packet stream.packet
	rm -rf *-build *build.tmp*
