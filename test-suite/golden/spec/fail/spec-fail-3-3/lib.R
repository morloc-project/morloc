mk_temp <- function(c) list(c = c)
temps <- function(c) list(mk_temp(1L), mk_temp(c))
strict <- function(c) from_plain(c)
degrees <- function(t) t$c

from_plain <- function(c) {
  if (c < 0) stop("too cold")
  mk_temp(c)
}

to_plain <- function(t) {
  if (t$c < 0) stop("too cold")
  t$c
}

pair_one <- function(c) list("a", mk_temp(c))
pairs <- function(c) list(list("a", mk_temp(c)), list("b", mk_temp(2L)))
