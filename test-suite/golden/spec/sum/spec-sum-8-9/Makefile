all:
	rm -f obs.txt *.err
	rm -rf nexus nexus-build; morloc make -o nexus neg_01_py_pool.loc > /dev/null 2> neg_01_py_pool.err; echo "neg_01_py_pool.loc $$? $$(grep -c -F 'cross into a pool of language' neg_01_py_pool.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_02_cpp_pool.loc > /dev/null 2> neg_02_cpp_pool.err; echo "neg_02_cpp_pool.loc $$? $$(grep -c -F 'cross into a pool of language' neg_02_cpp_pool.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_03_form_list.loc > /dev/null 2> neg_03_form_list.err; echo "neg_03_form_list.loc $$? $$(grep -c -F 'is one item' neg_03_form_list.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_04_many.loc > /dev/null 2> neg_04_many.err; echo "neg_04_many.loc $$? $$(grep -c -F 'is one item' neg_04_many.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_05_check.loc > /dev/null 2> neg_05_check.err; echo "neg_05_check.loc $$? $$(grep -c -F 'does not apply to an alphabet' neg_05_check.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_06_form_bytes_inline.loc > /dev/null 2> neg_06_form_bytes_inline.err; echo "neg_06_form_bytes_inline.loc $$? $$(grep -c -F 'takes no' neg_06_form_bytes_inline.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_07_unroll.loc > /dev/null 2> neg_07_unroll.err; echo "neg_07_unroll.loc $$? $$(grep -c -F 'does not apply to an alphabet' neg_07_unroll.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_08_native.loc > /dev/null 2> neg_08_native.err; echo "neg_08_native.loc $$? $$(grep -c -F 'form of its own' neg_08_native.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_09_newline_lines.loc > /dev/null 2> neg_09_newline_lines.err; echo "neg_09_newline_lines.loc $$? $$(grep -c -F 'has a newline as a symbol' neg_09_newline_lines.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_10_stdin.loc > /dev/null 2> neg_10_stdin.err; echo "neg_10_stdin.loc $$? $$(grep -c -F 'only for a `Str` argument' neg_10_stdin.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_11_native_cpp.loc > /dev/null 2> neg_11_native_cpp.err; echo "neg_11_native_cpp.loc $$? $$(grep -c -F 'form of its own' neg_11_native_cpp.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_12_default_array.loc > /dev/null 2> neg_12_default_array.err; echo "neg_12_default_array.loc $$? $$(grep -c -F 'has the wrong shape' neg_12_default_array.err)" >> obs.txt
	rm -rf nexus nexus-build; morloc make -o nexus neg_13_form_bytes_single.loc > /dev/null 2> neg_13_form_bytes_single.err; echo "neg_13_form_bytes_single.loc $$? $$(grep -c -F 'is for an alphabet sequence' neg_13_form_bytes_single.err)" >> obs.txt

clean:
	rm -rf nexus nexus-build pools
	rm -rf *-build *build.tmp*
	rm -f *.err
