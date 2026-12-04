all:
	rm -f *.err obs.txt
	if morloc make -o nexus main.loc 2> build.err; then echo UNEXPECTED_SUCCESS; elif grep -q "which a bracket bound cannot call" build.err; then echo "OK refused"; else echo WRONG_ERROR; fi > obs.txt

clean:
	rm -rf nexus pools log __pycache__ *.err
	rm -rf *-build *build.tmp*
