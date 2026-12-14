all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- recRead ---" >> obs.txt
	./nexus recRead 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- recOnce ---" >> obs.txt
	./nexus recOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- recTwice ---" >> obs.txt
	./nexus recTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- recRoot ---" >> obs.txt
	./nexus recRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- tagRead ---" >> obs.txt
	./nexus tagRead 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- tagOnce ---" >> obs.txt
	./nexus tagOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- tagTwice ---" >> obs.txt
	./nexus tagTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- tagRoot ---" >> obs.txt
	./nexus tagRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condRead ---" >> obs.txt
	./nexus condRead 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condOnce ---" >> obs.txt
	./nexus condOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condTwice ---" >> obs.txt
	./nexus condTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- condRoot ---" >> obs.txt
	./nexus condRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- sharedRead ---" >> obs.txt
	./nexus sharedRead 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- sharedOnce ---" >> obs.txt
	./nexus sharedOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- sharedTwice ---" >> obs.txt
	./nexus sharedTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- sharedRoot ---" >> obs.txt
	./nexus sharedRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- listRead ---" >> obs.txt
	./nexus listRead 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- listOnce ---" >> obs.txt
	./nexus listOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- listTwice ---" >> obs.txt
	./nexus listTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- listRoot ---" >> obs.txt
	./nexus listRoot 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
