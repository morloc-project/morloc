all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	for h in P R; do for p in C Rs P R; do \
	  ./nexus sizes$$h$$p '[3,0,2]' -s; ./nexus sizes$$h$$p '[2000000,5]' -s; ./nexus words$$h$$p -s; \
	done; done >> obs.txt 2>> obs.err
