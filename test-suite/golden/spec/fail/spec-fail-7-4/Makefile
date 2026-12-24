# in parts: the pool of all the cases at once takes several GB
all:
	: > build.err; : > obs.txt; : > obs.err
	for k in 0 1 2 3 4 5 6 7; do \
	  python3 ../../../../integration/suites/try-coverage/cases.py batch rust $$k 8 > main.loc && \
	  morloc make -o nexus main.loc 2>> build.err && \
	  python3 ../../../../integration/suites/try-coverage/commands.py ./nexus main.loc >> obs.txt 2>> obs.err || exit 1; \
	done
