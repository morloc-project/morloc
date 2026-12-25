define run
	printf '%s: ' "$(1)" >> obs.txt; ./nexus $(1) >> obs.txt 2>> obs.err || echo refused >> obs.txt
endef

all:
	rm -f *.err *.vs *.stream
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus -f voidstar mkDna GATTACA > dna.vs 2>> obs.err
	./nexus -f voidstar mkHi "$$(printf 'A\303\277')" > hi.vs 2>> obs.err
	./nexus -f voidstar mkBase '["BA","BC"]' > base.vs 2>> obs.err
	./nexus -f voidstar mkText GATTACA > text.vs 2>> obs.err
	./nexus -f voidstar mkNamed '{"name":"s1","bases":"GATTACA"}' > named.vs 2>> obs.err
	./nexus writeDna dna.stream GATTACA 2>> obs.err
	./nexus writeDna dna2.stream GATTACA 2>> obs.err
	./nexus writeBytes bytes.stream '[1,2]' 2>> obs.err
	LC_ALL=C sed 's/GATTACA/GATXACA/' dna.stream > bad.stream
	-./nexus -f voidstar idBytes dna.vs > out.vs 2>> obs.err
	$(call run,sumPy dna.vs)
	$(call run,sumCpp dna.vs)
	$(call run,sumR dna.vs)
	$(call run,sumRust dna.vs)
	$(call run,idBytes dna.vs)
	$(call run,sumPy text.vs)
	$(call run,idBytes text.vs)
	$(call run,namedPy named.vs)
	$(call run,vec7 dna.vs)
	$(call run,sumPy hi.vs)
	$(call run,sumPy dna.stream)
	$(call run,loadPy dna.vs)
	$(call run,loadRust dna.stream)
	$(call run,loadTextPy dna.vs)
	$(call run,loadTextCpp dna.vs)
	$(call run,loadTextR dna.vs)
	$(call run,loadTextRust dna.vs)
	$(call run,loadTextPy dna.stream)
	$(call run,ifilePy dna.stream)
	$(call run,ifileCpp dna.stream)
	$(call run,ifileR dna.stream)
	$(call run,ifileRust dna.stream)
	$(call run,istreamPy dna.stream)
	$(call run,argIFile dna.stream)
	printf 'pipeDna | stdinRust: ' >> obs.txt; ./nexus -f packet @ pipeDna GATTACA 2>> obs.err | ./nexus stdinRust >> obs.txt 2>> obs.err || echo refused >> obs.txt
	$(call run,sumPy out.vs)
	$(call run,loadDna dna.vs)
	$(call run,loadDna out.vs)
	$(call run,mkBase base.vs)
	$(call run,loadTextPy hi.vs)
	$(call run,sumPy base.vs)
	$(call run,vec3 dna.vs)
	$(call run,vec7 text.vs)
	$(call run,loadDna text.vs)
	$(call run,appendDna dna.stream)
	$(call run,appendBytes dna.stream)
	$(call run,concatFiles dna.stream dna2.stream cat.stream)
	$(call run,concatFiles dna.stream bytes.stream mix.stream)
	$(call run,sumPy bad.stream)
	$(call run,loadTextPy bad.stream)
	$(call run,ifilePy bad.stream)
	$(call run,istreamPy bad.stream)
	printf 'bad.stream | stdinRust: ' >> obs.txt; ./nexus stdinRust < bad.stream >> obs.txt 2>> obs.err || echo refused >> obs.txt

clean:
	rm -rf nexus pools *.err *.vs *.stream __pycache__
	rm -rf *-build *build.tmp*
