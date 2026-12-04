all:
	rm -f *.err obs.txt
	if morloc make -o nexus main.loc 2> build.err; then echo "UNEXPECTED_SUCCESS" > obs.txt; elif grep -q "reads data" build.err; then echo "build_rejected" > obs.txt; else echo "WRONG_ERROR" > obs.txt; fi

clean:
	rm -rf nexus pools log __pycache__ *.err
	rm -rf *-build *build.tmp*
