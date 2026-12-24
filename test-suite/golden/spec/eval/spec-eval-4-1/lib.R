boom <- function(x) stop("native")
add <- function(x, y) x + y
total <- function(p) p[[1]] + p[[2]]
note <- function(p) {
  cat("noted\n", file = stderr())
  p[[2]]
}
