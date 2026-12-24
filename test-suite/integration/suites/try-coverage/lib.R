roll <- function(n) n + 100L
boom <- function(n) { if (n < 1) stop("boom"); n }
add <- function(a, b) a + b
total <- function(p) p[[1]] + p[[2]]
sumL <- function(xs) sum(unlist(xs))
p_pack <- function(n) list(n = n)
p_unpack <- function(p) { if (p$n < 1) stop("cannot send"); p$n }
mkP <- p_pack
valP <- function(p) p$n
