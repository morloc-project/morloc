define run
	printf '%s: ' "$(1)" >> obs.txt; ./nexus $(1) >> obs.txt 2>> obs.err || echo refused >> obs.txt
endef

all:
	rm -f *.err *.stream
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus writeRows good.stream '[[1,2,3],[4,5,6]]' 2>> obs.err
	./nexus writeRows bad.stream '[[1,2,3],[4,5]]' 2>> obs.err
	$(call run,loadRows good.stream)
	$(call run,ifileRows good.stream)
	$(call run,istreamRows good.stream)
	$(call run,argRows good.stream)
	$(call run,argIFile good.stream)
	printf 'good.stream | stdinRows: ' >> obs.txt; ./nexus stdinRows < good.stream >> obs.txt 2>> obs.err || echo refused >> obs.txt
	$(call run,loadRows bad.stream)
	$(call run,ifileRows bad.stream)
	$(call run,istreamRows bad.stream)
	$(call run,argRows bad.stream)
	$(call run,argIFile bad.stream)
	printf 'bad.stream | stdinRows: ' >> obs.txt; ./nexus stdinRows < bad.stream >> obs.txt 2>> obs.err || echo refused >> obs.txt

clean:
	rm -rf nexus pools *.err *.stream __pycache__
	rm -rf *-build *build.tmp*
