# refuse LANG TYPE LITERAL [DECL]: build a program whose literal does not fit
# where LANG's pool holds it. Each case has a directory of its own.
n=0
refuse() {
  n=$((n + 1)); d=$(printf 'case-%02d' $n)
  mkdir -p "$d"
  one "$@" > "$d/out" &
  [ $((n % 4)) -ne 0 ] || wait
}
one() (
  cd "$d"
  lang=$1; type=$2; lit=$3
  case $lang in
    Cpp) f=ident.hpp; m=root-cpp ;; Py) f=ident.py; m=root-py ;;
    R) f=ident.R; m=root-r ;; Rust) f=ident.rs; m=root-rust ;;
  esac
  {
    echo 'module main (f)'
    echo "import $m"
    [ -n "$4" ] && echo "$4"
    echo "source $lang from \"../$f\" (\"ident\")"
    echo "ident :: $type -> $type"
    echo "f = ident $lit"
  } > case.loc
  printf '%s %s %s: ' "$lang" "$type" "$lit"
  if morloc make -o case case.loc > case.err 2>&1; then echo built
  else grep -oE '(Integer|Float) literal .*' case.err | head -1 | grep . || echo "failed otherwise"
  fi
)
for l in Cpp Rust; do
  refuse $l I8 -129; refuse $l I8 128; refuse $l U8 -1
  refuse $l U64 18446744073709551616; refuse $l F32 1e39
done
refuse Cpp Int 2147483648; refuse Cpp Int -2147483649
refuse Rust Int 9223372036854775808
refuse Py I8 128
refuse R I8 128; refuse R Int 9007199254740993
refuse R I64 -9223372036854775808; refuse R U64 9223372036854775808
refuse Cpp '[I8]' '[1, 300]'
refuse Cpp Age 300 'newtype Age = U8'
wait
cat case-*/out
