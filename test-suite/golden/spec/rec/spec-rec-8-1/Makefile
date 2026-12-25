define shape
	{ echo '$(2)'; cat fields.rs; } > held.rs
	rm -rf nexus nexus-build
	morloc make -o nexus main.loc 2> build-$(1).err || echo "$(1): does not build" >> obs.txt
	[ ! -e nexus ] || { sh calls.sh > obs-$(1).txt; cmp -s obs-$(1).txt exp-calls.txt && echo "$(1): as expected" || { echo "$(1): differs"; diff exp-calls.txt obs-$(1).txt; }; } >> obs.txt
endef

all:
	rm -f *.err obs*.txt
	$(call shape,own,pub type P<T> = T;)
	$(call shape,box,pub type P<T> = Box<T>;)
	$(call shape,arc,pub type P<T> = std::sync::Arc<T>;)

clean:
	rm -rf nexus pools held.rs obs-*.txt *.err *-build *build.tmp* __pycache__
