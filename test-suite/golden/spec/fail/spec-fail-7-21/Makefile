all:
	morloc make -o nexus main.loc 2> build.err
	morloc make --debug -o nexus-debug main.loc 2>> build.err
	printf 0 > zero.txt
	printf 7 > seven.txt
	./nexus -f packet rMake 0 > table.mpk 2>> obs.err
	{ for c in "nexus parsed n:zero.txt" "nexus parsed n:seven.txt" "nexus rNoMessage -- -2" "nexus rNoMessage 7" "nexus rTable table.mpk" \
	  "nexus-debug rRecorded 0" "nexus-debug rRecorded 7"; do \
	  echo "$$c $$(timeout 30 ./$$c 2>> obs.err || echo "exit $$?")"; \
	done; } > obs.txt

clean:
	rm -rf nexus* __pycache__ zero.txt seven.txt table.mpk *.err
