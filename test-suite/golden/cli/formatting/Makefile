all:
	rm -f *.err obs.txt z*
	morloc make -o nexus main.loc 2> build.err
	# 0
	./nexus -f json f0 '[1,2,3,4,5,6]' > z0.json
	./nexus -f packet -o z0.pkt f0 z0.json
	./nexus -f voidstar f0 z0.pkt > z0.dat
	./nexus f0 z0.pkt > obs.txt 2> obs.err
	# 1
	./nexus -f json f1 '[["abc",5],["def",6]]' > z1.json
	./nexus -f packet -o z1.pkt f1 z1.json
	./nexus -f voidstar f1 z1.pkt > z1.dat
	./nexus f1 z1.pkt 2>> obs.err  >> obs.txt
	# 2
	./nexus -f json f2 '[["abc","def"],[5,6]]' > z2.json
	./nexus -f packet -o z2.pkt f2 z2.json
	./nexus -f voidstar f2 z2.pkt > z2.dat
	./nexus f2 z2.pkt 2>> obs.err  >> obs.txt
	# 3
	./nexus -f json f3 '[[[[9,9,9],[1,2],7],[[4,4,4,4],[3,4,5],8]],9]' > z3.json
	./nexus -f packet -o z3.pkt f3 z3.json
	./nexus -f voidstar f3 z3.pkt > z3.dat
	./nexus f3 z3.pkt 2>> obs.err  >> obs.txt
	# 4
	./nexus -f json f4 '[[[6,7]]]' > z4.json
	./nexus -f packet -o z4.pkt f4 z4.json
	./nexus -f voidstar f4 z4.pkt > z4.dat
	./nexus f4 z4.pkt 2>> obs.err  >> obs.txt
	# 5
	./nexus -f json f5 '[[[["abc","defg"],[1,2],7],[["hijkl","mnopqrs"],[3,4,5],8]],9]' > z5.json
	./nexus -f packet -o z5.pkt f5 z5.json
	./nexus -f voidstar f5 z5.pkt > z5.dat
	./nexus f5 z5.pkt 2>> obs.err  >> obs.txt

clean:
	rm -rf nexus pools z* __pycache__
	rm -rf *-build *build.tmp*
