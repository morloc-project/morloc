# n reads of batch b, read i of length 10 * b + i %% 7 + len; in read `at`
# (from 0), symbol `bad` (from 0) is the byte `byte`.
reads_of <- function(b, n, len, at, bad, byte) {
  lapply(seq_len(n) - 1L, function(i) {
    x <- charToRaw(paste(rep(c("A", "C", "G", "T"), length.out = 10L * b + i %% 7L + len), collapse = ""))
    if (i == at) x[bad + 1L] <- as.raw(byte)
    x
  })
}
count_reads <- function(b, xs) sum(vapply(xs, function(x) length(x) >= 10L * b && length(x) < 10L * b + 7L, logical(1)))
