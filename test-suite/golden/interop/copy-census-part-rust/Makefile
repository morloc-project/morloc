all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- partRec ---" >> obs.txt
	./nexus partRec 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- partList ---" >> obs.txt
	./nexus partList 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- partTuple ---" >> obs.txt
	./nexus partTuple 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- partNested ---" >> obs.txt
	./nexus partNested 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- partParam ---" >> obs.txt
	./nexus partParam 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- partGive ---" >> obs.txt
	./nexus partGive 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- shallowRoot ---" >> obs.txt
	./nexus shallowRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- shallowStep ---" >> obs.txt
	./nexus shallowStep 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- partKept ---" >> obs.txt
	./nexus partKept 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condOne ---" >> obs.txt
	./nexus condOne 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condBoth ---" >> obs.txt
	./nexus condBoth 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condLate ---" >> obs.txt
	./nexus condLate 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- handleRoot ---" >> obs.txt
	./nexus handleRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- deadBorrow ---" >> obs.txt
	./nexus deadBorrow 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
