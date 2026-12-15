all:
	rm -f obs.txt
	morloc make -o nexus main.loc
	./nexus rsWiden GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsNarrowText GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsNarrowSeq GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsKept GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsLast GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsToBytes GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsFromBytes GATTACAGATTACAGATTACA >> obs.txt
	./nexus rsFromBytes GATTACAGATNACAGATTACA >> obs.txt
	./nexus cppWiden GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppNarrowText GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppNarrowSeq GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppKept GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppLast GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppToBytes GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppFromBytes GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppFromBytes GATTACAGATNACAGATTACA >> obs.txt
	./nexus cppPairToBytes GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppPairFromBytes GATTACAGATTACAGATTACA >> obs.txt
	./nexus cppPairFromBytes GATTACAGATNACAGATTACA >> obs.txt

clean:
	rm -rf nexus nexus-build
