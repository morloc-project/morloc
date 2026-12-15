all:
	rm -f obs.txt
	morloc make -o nexus main.loc
	./nexus taken GATTACA >> obs.txt
	./nexus takenFirst GATTACA >> obs.txt
	./nexus kept GATTACA >> obs.txt

clean:
	rm -rf nexus nexus-build
