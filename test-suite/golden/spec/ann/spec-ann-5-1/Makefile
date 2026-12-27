RUN = for f in direct inner passed; do MORLOC_CACHE_BASE=$(CURDIR)/cache ./nexus $$f 10 >> obs.txt 2>> obs.err; done

# The cache may outlive a test run: its entries are right for the sources they
# were made from.
all:
	mkdir -p cache
	echo 'price x = x * 2' > obs.txt
	printf 'def price(x):\n    return x * 2\n' > price.py
	morloc make -o nexus main.loc 2> build.err
	$(RUN)
	$(RUN)
	echo 'price x = x * 7' >> obs.txt
	printf 'def price(x):\n    return x * 7\n' > price.py
	morloc make -o nexus main.loc 2>> build.err
	$(RUN)
