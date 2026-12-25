p_pack <- function(n) { p <- new.env(); p$n <- n; p }
p_unpack <- function(p) {
  if (is.null(p$n)) stop("cannot send")
  p$n
}
mk <- p_pack
bad <- function(p) {
  if (p$n < 1L) {
    p$n <- NULL
    stop("bad")
  }
  p$n
}
