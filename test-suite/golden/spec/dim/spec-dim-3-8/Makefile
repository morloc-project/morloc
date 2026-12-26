all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus feat '[1]' '[1,2,3,4]' >> obs.txt 2>&1 || true
	./nexus feat '[1,2]' '[1]' >> obs.txt 2>&1 || true
	./nexus feat '[1,2,3]' '[1]' >> obs.txt 2>&1 || true
	./nexus tail '[1,2]' '[1]' >> obs.txt 2>&1 || true
	./nexus tail '[1,2,3]' '[1]' >> obs.txt 2>&1 || true
	./nexus back '[1,2,3,4,5,6,7]' >> obs.txt 2>&1 || true
	./nexus back '[1,2,3,4,5,6]' >> obs.txt 2>&1 || true
	./nexus half 5 >> obs.txt 2>&1 || true
	./nexus half -- -1 >> obs.txt 2>&1 || true
	./nexus bins 2 '[1,2,3]' >> obs.txt 2>&1 || true
	./nexus bins 0 '[1,2,3]' >> obs.txt 2>&1 || true
	./nexus down 5 >> obs.txt 2>&1 || true
	./nexus down 4 >> obs.txt 2>&1 || true

clean:
	rm -rf nexus pools *.err __pycache__
	rm -rf *-build *build.tmp*
