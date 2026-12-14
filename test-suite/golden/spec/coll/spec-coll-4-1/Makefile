all:
	rm -f *.err obs.txt
	morloc make -o npy main-py.loc 2>> build.err
	echo "--- py past ---" >> obs.txt
	./npy past 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py before ---" >> obs.txt
	./npy before 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py emptyLast ---" >> obs.txt
	./npy emptyLast 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py caught ---" >> obs.txt
	./npy caught 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py inRange ---" >> obs.txt
	./npy inRange 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	morloc make -o ncpp main-cpp.loc 2>> build.err
	echo "--- cpp past ---" >> obs.txt
	./ncpp past 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp before ---" >> obs.txt
	./ncpp before 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp emptyLast ---" >> obs.txt
	./ncpp emptyLast 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp caught ---" >> obs.txt
	./ncpp caught 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp inRange ---" >> obs.txt
	./ncpp inRange 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	morloc make -o nrust main-rust.loc 2>> build.err
	echo "--- rust past ---" >> obs.txt
	./nrust past 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust before ---" >> obs.txt
	./nrust before 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust emptyLast ---" >> obs.txt
	./nrust emptyLast 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust caught ---" >> obs.txt
	./nrust caught 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust inRange ---" >> obs.txt
	./nrust inRange 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	morloc make -o nr main-r.loc 2>> build.err
	echo "--- r past ---" >> obs.txt
	./nr past 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r before ---" >> obs.txt
	./nr before 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r emptyLast ---" >> obs.txt
	./nr emptyLast 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r caught ---" >> obs.txt
	./nr caught 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r inRange ---" >> obs.txt
	./nr inRange 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt

clean:
	rm -rf npy ncpp nrust nr pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
