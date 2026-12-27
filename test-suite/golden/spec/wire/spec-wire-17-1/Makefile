all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	bash run.sh >> obs.txt 2>> obs.err
