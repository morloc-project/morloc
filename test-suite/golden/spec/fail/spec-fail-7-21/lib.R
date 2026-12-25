p_pack <- function(n) structure(list(n = n), class = "P")
p_unpack <- function(p) {
  if (p$n == -2L) stop(structure(class = c("bad", "error", "condition"), list()))
  if (p$n < 1L) stop("cannot send")
  if (p$n == 9L) as.integer("nine")
  p$n
}
mk <- p_pack
check <- function(p) p$n
on_fork <- function(f, xs) {
  got <- suppressWarnings(parallel::mclapply(xs, f, mc.cores = 2))
  vapply(got, function(g) if (inherits(g, "try-error")) -1L else as.integer(g), 1L)
}
boom <- function(p) stop("boom")
both <- function(f, g, n) {
  a <- tryCatch(f(mk(9L)), warning = function(w) 1L, error = function(e) 2L)
  b <- tryCatch(g(mk(n)), error = function(e) -1L)
  a + b
}
make_table <- function(n) arrow::record_batch(x = seq_len(n))
rows <- function(t) nrow(t)
read_table <- function(path) stop("not the binary form")
