all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus nestedFirst 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus nestedLater 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus nestedManifold 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus readAfter 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus capturedBefore 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus aliasCaptured 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus borrowedFieldCaptured 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus doBlockAliasHeld 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus fullBefore 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
