all:
	morloc make -o nexus main.loc 2> build.err
	python3 -c "print([1] * 100000)" > big.json
	./nexus -f packet maker 4 > table.mpk
	{ for c in listPy listR listCpp listRust; do echo "$$c $$(./nexus $$c big.json t:x.txt) $$(./nexus $$c t:x.txt big.json) $$(./nexus $$c '[1]' t:x.txt)"; done; \
	  for c in tablePy tableR; do echo "$$c $$(./nexus $$c table.mpk t:x.txt) $$(./nexus $$c t:x.txt table.mpk)"; done; } > obs.txt 2> obs.err

clean:
	rm -rf nexus big.json table.mpk __pycache__ *.err
	rm -rf *-build *build.tmp*
