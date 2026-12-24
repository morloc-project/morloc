all:
	rm -f *.err obs.txt
	python3 ../../../../tools/native-types.py rust form table.txt > obs.txt 2> obs.err

clean:
	rm -rf cases nexus pools *.err *-build *build.tmp*
