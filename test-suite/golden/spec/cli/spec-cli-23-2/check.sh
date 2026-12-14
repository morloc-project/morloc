# Each check greps a report for something it must name; no check reads its
# wording.
names() {
  label=$1; file=$2; shift 2
  for want in "$@"; do
    if grep -qF -- "$want" "$file"; then echo "$label: names $want"; else echo "$label: MISSING $want"; fi
  done
}

./nexus opts --count y 2> e1.err
names unrolled e1.err 'opts' '--count' 'Int' 'y'

./nexus opts --size 1 x 2> e2.err
names unrolled-many e2.err '--size' '[Int]' 'value 2' 'x'

./nexus bundle --opts '{"aa":1,"bb":[1,"q"]}' 2> e3.err
names bundle e3.err 'bundle' '.bb[1]' '"q"'

./nexus bundle --bb '[1,"q"]' 2> e4.err
names bundle-field e4.err '--bb' '.[1]' '"q"'

./nexus many --n 1 --n z 2> e5.err
names many e5.err '--n' 'value 2' 'z'

./nexus lst lines.txt 2> e6.err
names list-file e6.err 'line 3' 'lines.txt' 'x'

./nexus lst - < lines.txt 2> e7.err
names list-stdin e7.err 'line 3' 'stdin'

./nexus lst '[1,x]' 2> e8.err
names list-inline e8.err '.[1]' 'x'

./nexus lst 3 2> e9.err
names list-scalar e9.err 'lst' 'argument 1' '3'

./nexus area --circle x 2> e10.err
names sum-flag e10.err 'area' '--circle' 'Real' 'x'

./nexus area --rect 1 y 2> e11.err
names sum-flag-second e11.err '--rect' 'value 2' 'y'
