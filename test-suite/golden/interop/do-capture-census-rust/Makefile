all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- once ---" >> obs.txt
	./nexus once 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- escaped ---" >> obs.txt
	./nexus escaped 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- readAfter ---" >> obs.txt
	./nexus readAfter 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- loopBuilt ---" >> obs.txt
	./nexus loopBuilt 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
