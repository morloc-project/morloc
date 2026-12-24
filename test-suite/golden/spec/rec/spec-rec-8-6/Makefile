define try
	rm -rf nexus nexus-build
	{ echo '$(3)'; cat struct.$(1); } > held.$(1)
	sed 's/LANG/$(2)/; s/root-EXT/root-$(4)/; s/EXT/$(1)/' main.loc.in > main.loc
	if morloc make -o nexus main.loc 2> build-$(1).err; then ./nexus run 3; else echo refused; fi >> obs.txt 2>> obs.err
endef

all:
	rm -f *.err obs.txt
	$(call try,rs,Rust,pub type F = f64;,rust)
	$(call try,rs,Rust,pub type F = f32;,rust)
	$(call try,hpp,Cpp,typedef double F;,cpp)
	$(call try,hpp,Cpp,typedef float F;,cpp)

clean:
	rm -rf nexus pools held.* main.loc *.err *-build *build.tmp*
