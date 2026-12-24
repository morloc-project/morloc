p_pack <- function(n) structure(list(n = n), class = "P")
p_unpack <- function(p) {
  if (p$n < 1L) stop("cannot send")
  p$n
}
big <- function(n) structure(list(n = n), class = "P")
attempt <- function(f, x) tryCatch(f(x), error = function(e) -1L)
