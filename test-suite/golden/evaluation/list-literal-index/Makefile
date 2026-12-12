all:
	rm -f *.err obs.txt
	morloc make -o npy main-py.loc 2>> build.err
	echo "--- py tPick 3 ---" >> obs.txt
	./npy tPick 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py tDrop 3 ---" >> obs.txt
	./npy tDrop 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py tShort 3 ---" >> obs.txt
	./npy tShort 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py tReread 3 ---" >> obs.txt
	./npy tReread 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py tRefail 3 ---" >> obs.txt
	./npy tRefail 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py tMulti 3 ---" >> obs.txt
	./npy tMulti 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- py tOut 3 ---" >> obs.txt
	./npy tOut 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	morloc make -o ncpp main-cpp.loc 2>> build.err
	echo "--- cpp tPick 3 ---" >> obs.txt
	./ncpp tPick 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp tDrop 3 ---" >> obs.txt
	./ncpp tDrop 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp tShort 3 ---" >> obs.txt
	./ncpp tShort 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp tReread 3 ---" >> obs.txt
	./ncpp tReread 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp tRefail 3 ---" >> obs.txt
	./ncpp tRefail 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp tMulti 3 ---" >> obs.txt
	./ncpp tMulti 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- cpp tOut 3 ---" >> obs.txt
	./ncpp tOut 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	morloc make -o nrust main-rust.loc 2>> build.err
	echo "--- rust tPick 3 ---" >> obs.txt
	./nrust tPick 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust tDrop 3 ---" >> obs.txt
	./nrust tDrop 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust tShort 3 ---" >> obs.txt
	./nrust tShort 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust tReread 3 ---" >> obs.txt
	./nrust tReread 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust tRefail 3 ---" >> obs.txt
	./nrust tRefail 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust tMulti 3 ---" >> obs.txt
	./nrust tMulti 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- rust tOut 3 ---" >> obs.txt
	./nrust tOut 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	morloc make -o nr main-r.loc 2>> build.err
	echo "--- r tPick 3 ---" >> obs.txt
	./nr tPick 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r tDrop 3 ---" >> obs.txt
	./nr tDrop 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r tShort 3 ---" >> obs.txt
	./nr tShort 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r tReread 3 ---" >> obs.txt
	./nr tReread 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r tRefail 3 ---" >> obs.txt
	./nr tRefail 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r tMulti 3 ---" >> obs.txt
	./nr tMulti 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt
	echo "--- r tOut 3 ---" >> obs.txt
	./nr tOut 3 >> obs.txt 2>> obs.err || echo failed >> obs.txt

clean:
	rm -rf npy ncpp nrust nr pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
