note <- function(s) cat("note: ", s, "\n", sep = "", file = stderr())
chk <- function(n) { note("chk"); if (n < 1) stop("bad"); n }
act <- function(a, b) { note("act"); a + b }
done <- function(n) { note("done"); n }
add <- function(a, b) a + b
inc <- function(n) n + 1L
dec <- function(n) n - 1L
