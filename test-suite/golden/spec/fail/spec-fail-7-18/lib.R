p_pack <- function(n) structure(list(n = n), class = "P")
p_unpack <- function(p) {
  if (p$n < 1L) stop("cannot send")
  if (p$n == 9L) as.integer("nine")
  p$n
}
mk <- p_pack
on_fork <- function(f, xs) {
  got <- suppressWarnings(parallel::mclapply(xs, f, mc.cores = 2))
  vapply(got, function(g) if (inherits(g, "try-error")) -1L else as.integer(g), 1L)
}
compute <- function(x) if (x < 1L) stop("bad") else mk(x)
with_argument <- function(f, x) f(compute(x))
with_warning <- function(f, x) tryCatch(f(mk(x)), warning = function(w) 0L)
rec <- function(x) if (x < 1L) list(x) else list(n = x)
