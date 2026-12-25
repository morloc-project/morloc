p_pack <- function(n) structure(list(n = n), class = "P")
p_unpack <- function(p) { if (p$n < 1) stop("r cannot send"); p$n }
mk <- p_pack
val <- function(p) p$n
add <- function(a, b) a + b
