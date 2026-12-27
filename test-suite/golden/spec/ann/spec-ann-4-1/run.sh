# run.sh CACHE LEVEL COMMAND NOTE: one run of a cached command. Prints the
# note, the result, and which of the lines of interest its stderr held.
echo "$4"
MORLOC_CACHE_BASE="$PWD/nexus-build/$1" MORLOC_CACHE_COMPRESSION_LEVEL=$2 ./nexus "$3" 5 2> run.err
cat run.err >> obs.err
grep -o -e 'computed [a-z]*' -e 'is not a readable cache file' run.err
exit 0
