PT = '{"name":"a","x":1.5,"ys":[1,2]}'
TREE = '{"value":1,"children":[{"value":2,"children":[]}]}'

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	for f in ptCpp ptPy ptR ptRust ptNexus; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f $(PT) >> obs.txt 2>> obs.err; \
	done
	for f in treeCpp treePy treeR treeRust treeNexus; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f $(TREE) >> obs.txt 2>> obs.err; \
	done
	for f in intsCpp intsPy intsR intsRust intsNexus; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f '[1,2]' >> obs.txt 2>> obs.err; \
	done
	for f in fnCpp fnPy fnR fnRust fnNexus opCpp opPy opR opRust opNexus; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f 1 >> obs.txt 2>> obs.err; \
	done
	for f in suspCpp suspPy suspNexus handleFnPy handleFnNexus genericPy; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f 1 >> obs.txt 2>> obs.err || echo failed >> obs.txt; \
	done
	for f in ptsCpp ptsPy ptsR ptsRust ptsNexus; do \
	  printf '%s ' $$f >> obs.txt; ./nexus $$f '['$(PT)']' >> obs.txt 2>> obs.err; \
	done

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
