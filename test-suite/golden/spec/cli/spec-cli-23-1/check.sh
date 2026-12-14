# Each check greps a report for something it must name; no check reads its
# wording.
names() {
  label=$1; file=$2; shift 2
  for want in "$@"; do
    if grep -qF -- "$want" "$file"; then echo "$label: names $want"; else echo "$label: MISSING $want"; fi
  done
}

./nexus bday ggg Weena 2> e1.err
names root-word e1.err 'bday' 'argument 1' 'Int' 'ggg'

./nexus pts '[[1,[1.0,2]],[2,[3,"x"]]]' 2> e2.err
names nested e2.err '.[1][1][1]' '"x"' '[(Int, [Real])]' '^^^'

./nexus pts '[[1,[1.0,2]],[2,[3,abc]]]' 2> e3.err
names nested-word e3.err '.[1][1][1]' 'abc'

./nexus pts '[[1,[1.0,2]],[2,[3,4]]' 2> e4.err
names unclosed e4.err '^'

./nexus rec rec.json 2> e5.err
names file e5.err 'rec.json' 'line 3' '.ages[1]' '"x"'

./nexus rec - < rec.json 2> e6.err
names stdin e6.err 'stdin' 'line 3' '.ages[1]'

./nexus rec '{"name":"a","agse":[1],"tags":[]}' 2> e7.err
names missing-field e7.err 'ages'

./nexus rec '["a",[1],[["t",1]]]' 2> e8.err
names array-form e8.err '.[2][0][1]' 'tags'

./nexus color Purple 2> e9.err
names enum e9.err 'Red' 'Purple'

./nexus age --age 1.5 2> e10.err
names option e10.err '--age' '1.5' 'Int'
