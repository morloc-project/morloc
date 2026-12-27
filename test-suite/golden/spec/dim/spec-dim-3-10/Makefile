all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus dotBox '{"Box":[[1,2]]}' '[1,2]' >> obs.txt 2>&1 || true
	./nexus dotBox '{"Box":[[1,2,3]]}' '[1,2]' >> obs.txt 2>&1 || true
	./nexus rest 3 '{"Box":[[1,2,3]]}' '[]' >> obs.txt 2>&1 || true
	./nexus rest 0 '{"Box":[[1,2,3]]}' '[]' >> obs.txt 2>&1 || true
	./nexus rest 4 '{"Box":[[1,2,3]]}' '[[1]]' >> obs.txt 2>&1 || true
	./nexus rest 4 '{"Box":[[1,2,3]]}' '[[1,2]]' >> obs.txt 2>&1 || true
	./nexus pick 1 '"Neither"' '[1]' '[]' >> obs.txt 2>&1 || true
	./nexus pick 1 '{"Lone":[[1,2]]}' '[1,2]' '[[1]]' >> obs.txt 2>&1 || true
	./nexus pick 1 '{"Lone":[[1,2]]}' '[1]' '[]' >> obs.txt 2>&1 || true
	./nexus pick 1 '{"Lone":[[1,2]]}' '[1,2]' '[[1,2]]' >> obs.txt 2>&1 || true
	./nexus pick -- -1 '{"Lone":[[1,2]]}' '[1,2]' '[]' >> obs.txt 2>&1 || true
	./nexus pick 1 '{"Both":[[1,2],[3]]}' '[1,2]' '[[]]' >> obs.txt 2>&1 || true
	./nexus pick 1 '{"Both":[[1,2],[3,4]]}' '[1,2]' '[]' >> obs.txt 2>&1 || true
	./nexus boxes '[{"Box":[[1,2]]},{"Box":[[3,4]]}]' null >> obs.txt 2>&1 || true
	./nexus boxes '[{"Box":[[1,2]]},{"Box":[[3]]}]' null >> obs.txt 2>&1 || true
	./nexus boxes '[{"Box":[[1,2]]}]' '[1]' >> obs.txt 2>&1 || true
	./nexus inner '{"Box":[{"tag":"a","held":{"Both":[[1],[2]]}}]}' '[1]' >> obs.txt 2>&1 || true
	./nexus inner '{"Box":[{"tag":"a","held":{"Both":[[1],[2,3]]}}]}' '[1]' >> obs.txt 2>&1 || true
	./nexus chunk '{"Chunk":[7,[1,2]]}' '[1,2]' >> obs.txt 2>&1 || true
	./nexus chunk '{"Chunk":[7,[1,2]]}' '[1]' >> obs.txt 2>&1 || true
	./nexus chunk '{"Pair":[[1,2]]}' '[1]' >> obs.txt 2>&1 || true
	./nexus chunk '{"Pair":[[1,2,3]]}' '[1]' >> obs.txt 2>&1 || true
	./nexus stack '{"Box":[[1]]}' '{"Box":[[1,2]]}' '[1,2,3]' >> obs.txt 2>&1 || true
	./nexus stack '{"Box":[[1]]}' '{"Box":[[1,2]]}' '[1,2]' >> obs.txt 2>&1 || true
	./nexus area '{"Box":[[1,2,3]]}' >> obs.txt 2>&1 || true
	./nexus area '{"Box":[[1,2]]}' >> obs.txt 2>&1 || true
	./nexus grid 2 '{"L":[[1]]}' '{"R":[[1,2]]}' '[]' >> obs.txt 2>&1 || true
	./nexus grid 3 '{"L":[[1]]}' '{"R":[[1,2]]}' '[]' >> obs.txt 2>&1 || true
	./nexus either 5 '{"First":[[1]]}' '[]' >> obs.txt 2>&1 || true
	./nexus either 5 '{"Second":[[]]}' '[]' >> obs.txt 2>&1 || true
	./nexus wrapped '[1,{"Box":[[1,2]]}]' '{"Box":[[1,2]]}' >> obs.txt 2>&1 || true
	./nexus wrapped '[1,{"Box":[[1,2]]}]' '{"Box":[[1]]}' >> obs.txt 2>&1 || true
	if morloc make -o tree tree.loc 2> tree.err; then echo UNEXPECTED >> obs.txt; else grep -o 'In .*' tree.err >> obs.txt; fi

clean:
	rm -rf nexus tree pools *.err __pycache__
	rm -rf *-build *build.tmp*
