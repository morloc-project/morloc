all:
	rm -f obs.txt
	morloc make -o nexus main.loc
	for f in wRust wCpp wPy wR wNexus; do \
	  ./nexus $$f '{"Ok":["GATTACA"]}' >> obs.txt; \
	  ./nexus $$f '{"Err":["boom"]}' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt; \
	done

clean:
	rm -rf nexus nexus-build __pycache__
