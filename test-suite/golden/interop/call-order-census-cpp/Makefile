all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- labeled ---" >> obs.txt
	./nexus labeled 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- three ---" >> obs.txt
	./nexus three 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- foreign ---" >> obs.txt
	./nexus foreign 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- trailing ---" >> obs.txt
	./nexus trailing 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- tupleKeep ---" >> obs.txt
	./nexus tupleKeep 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- lambdaFirst ---" >> obs.txt
	./nexus lambdaFirst 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- effectBetween ---" >> obs.txt
	./nexus effectBetween 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- keeperFirst ---" >> obs.txt
	./nexus keeperFirst 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- plainLast ---" >> obs.txt
	./nexus plainLast 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- plainLastCall ---" >> obs.txt
	./nexus plainLastCall 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
