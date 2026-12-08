all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus pooled 2>> obs.err >> obs.txt
	./nexus listed '["BC","BT","BA"]' 2>> obs.err >> obs.txt
	./nexus pure BG 2>> obs.err >> obs.txt
	./nexus viaStr BG 2>> obs.err >> obs.txt
	./nexus viaFac BG 2>> obs.err >> obs.txt

clean:
	rm -rf nexus pools log __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
