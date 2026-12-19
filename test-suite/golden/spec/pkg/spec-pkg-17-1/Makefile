all:
	rm -f *.err obs.txt
	env -u _MORLOC_STRICT_CONDA _MORLOC_ENV=t _MORLOC_ENV_CONTRACT=1 _MORLOC_BUILD_HOOK=$(CURDIR)/hook.sh CONDA_PREFIX=$(CURDIR)/fake morloc make -o managed main.loc 2> build.err
	./managed runTool 1 >> obs.txt 2>> obs.err
	env -u _MORLOC_ENV -u _MORLOC_BUILD_HOOK -u _MORLOC_STRICT_CONDA morloc make -o plain main.loc 2>> build.err
	./plain runTool 1 >> obs.txt 2>> obs.err

clean:
	rm -rf managed plain __pycache__ *.err
	rm -rf *-build *build.tmp*
