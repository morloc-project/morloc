all:
	rm -f *.err obs.txt
	@for f in neg_*.loc; do \
	  if morloc make -o nexus $$f > /dev/null 2> $$f.err; then echo "$$f UNEXPECTED" >> obs.txt; \
	  else echo "$$f $$(grep -c '@encoding' $$f.err)" >> obs.txt; fi; \
	done
	morloc make -o nexus pos_arg_alias.loc 2> build.err
	./nexus f '"AQI="' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
