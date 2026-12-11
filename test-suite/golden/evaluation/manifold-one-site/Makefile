all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus twiceCpp 5 >> obs.txt 2>> obs.err
	./nexus twiceRust 5 >> obs.txt 2>> obs.err
	./nexus letBodyCpp 5 >> obs.txt 2>> obs.err
	./nexus letBodyRust 5 >> obs.txt 2>> obs.err
	./nexus hofCpp 5 >> obs.txt 2>> obs.err
	./nexus hofRust 5 >> obs.txt 2>> obs.err
	./nexus whereCpp 5 >> obs.txt 2>> obs.err
	./nexus whereRust 5 >> obs.txt 2>> obs.err
	./nexus armsCpp 5 >> obs.txt 2>> obs.err
	./nexus armsCpp 2 >> obs.txt 2>> obs.err
	./nexus armsRust 5 >> obs.txt 2>> obs.err
	./nexus armsRust 2 >> obs.txt 2>> obs.err
	./nexus armTwiceCpp 5 >> obs.txt 2>> obs.err
	./nexus armTwiceCpp 2 >> obs.txt 2>> obs.err
	./nexus armTwiceRust 5 >> obs.txt 2>> obs.err
	./nexus armTwiceRust 2 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
