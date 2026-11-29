FIX = sed 's/file .[^:]*:/file:/'

all:
	rm -f *.err obs.txt *.vs three.json two.json list.json rows.json pair.json opt.json
	morloc make -o nexus main.loc 2> build.err
	./nexus -f json mk3 > three.json 2>> obs.err
	./nexus -f voidstar mk3 > three.vs 2>> obs.err
	./nexus -f json mk2 > two.json 2>> obs.err
	./nexus -f voidstar mk2 > two.vs 2>> obs.err
	./nexus -f voidstar mkList > list.vs 2>> obs.err
	./nexus -f json mkList > list.json 2>> obs.err
	./nexus -f json mkRows > rows.json 2>> obs.err
	./nexus -f voidstar mkRows > rows.vs 2>> obs.err
	./nexus -f json mkPair > pair.json 2>> obs.err
	./nexus -f voidstar mkRec > rec.vs 2>> obs.err
	./nexus -f json mkOpt > opt.json 2>> obs.err
	./nexus -f voidstar bigRows 200000 > big.vs 2>> obs.err
	echo "--- json, wrong length ---" > obs.txt
	./nexus len2 '[1,2,3]' >> obs.txt 2>&1 || true
	echo "--- json file, wrong length ---" >> obs.txt
	./nexus len2 three.json 2>&1 | $(FIX) >> obs.txt || true
	echo "--- voidstar, wrong length ---" >> obs.txt
	./nexus len2 three.vs 2>&1 | $(FIX) >> obs.txt || true
	echo "--- voidstar list, wrong length ---" >> obs.txt
	./nexus len2 list.vs 2>&1 | $(FIX) >> obs.txt || true
	echo "--- json file list, wrong length ---" >> obs.txt
	./nexus len2 list.json 2>&1 | $(FIX) >> obs.txt || true
	echo "--- json file, nested in a list ---" >> obs.txt
	./nexus rows2 rows.json 2>&1 | $(FIX) >> obs.txt || true
	echo "--- voidstar, nested in a list ---" >> obs.txt
	./nexus rows2 rows.vs 2>&1 | $(FIX) >> obs.txt || true
	echo "--- json file, in a tuple ---" >> obs.txt
	./nexus pair2 pair.json 2>&1 | $(FIX) >> obs.txt || true
	echo "--- voidstar, in a record ---" >> obs.txt
	./nexus rec2 rec.vs 2>&1 | $(FIX) >> obs.txt || true
	echo "--- json file, in an optional ---" >> obs.txt
	./nexus opt2 opt.json 2>&1 | $(FIX) >> obs.txt || true
	echo "--- voidstar, large, last row wrong ---" >> obs.txt
	MORLOC_FRAME_WORKERS=4 ./nexus rows2 big.vs 2>&1 | $(FIX) >> obs.txt || true
	echo "--- json file, right length ---" >> obs.txt
	./nexus len2 two.json >> obs.txt 2>&1 || true
	echo "--- voidstar, right length ---" >> obs.txt
	./nexus len2 two.vs >> obs.txt 2>&1 || true

clean:
	rm -rf nexus pools *err __pycache__ three.json two.json list.json rows.json pair.json opt.json *.vs
	rm -rf *-build *build.tmp*
