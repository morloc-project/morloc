roll <- function(n) {
  cat("ran\n", file = stderr())
  if (n > 100) stop("bad roll")
  n + 100L
}

withS <- function(s, n) s() + n

look <- function(n) {
  cat("look\n", file = stderr())
  n
}
