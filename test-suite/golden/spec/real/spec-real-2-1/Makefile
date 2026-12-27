ORDERS = Pcr Prc Cpr Crp Rpc Rcp

all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	./nexus viaPy '[3.0,4.5]' >> obs.txt 2>> obs.err
	for o in $(ORDERS); do \
	  for c in lam comp; do ./nexus $$c$$o '[3.0,4.5]'; done; \
	  ./nexus two$$o 10 '[3.0,4.5]'; \
	  ./nexus fold$$o '[1.0,2.0]' '[3.0,4.5]'; \
	done >> obs.txt 2>> obs.err
	./nexus noted '[3.0,4.5]' >> obs.txt 2>> obs.err
