all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus sines '["Sin","Cos","Sin"]' > obs.txt 2> obs.err
	./nexus unbox '{"Box":[7,"a"]}' >> obs.txt 2>> obs.err
	./nexus held 3 >> obs.txt 2>> obs.err
	./nexus sent 4 >> obs.txt 2>> obs.err

clean:
	rm -rf __pycache__
	rm -rf nexus nexus-* pools *.err *-build *build.tmp*
