all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- keptTwice ---" >> obs.txt
	./nexus keptTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- keptTwiceRead ---" >> obs.txt
	./nexus keptTwiceRead 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- keptThrice ---" >> obs.txt
	./nexus keptThrice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- keptList ---" >> obs.txt
	./nexus keptList 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- keptOnce ---" >> obs.txt
	./nexus keptOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
