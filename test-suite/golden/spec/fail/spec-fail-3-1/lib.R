roll <- function(x) x
neg <- function(x) -x
add <- function(x, y) x + y
work <- function(x) {
  cat("work\n", file = stderr())
  x
}
boom <- function(x) stop("native")
touch <- function(x) NULL
