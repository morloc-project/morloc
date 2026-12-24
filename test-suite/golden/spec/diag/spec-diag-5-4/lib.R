odd <- function(n) if (n > 5) list("a") else c(n)
size <- function(xs) length(xs)
mk <- function(n) function(x) x + n
tick <- function(n) invisible(NULL)
chk <- function(n) { if (n > 100) stop("too big"); n }
inc <- function(n) n + 1L
