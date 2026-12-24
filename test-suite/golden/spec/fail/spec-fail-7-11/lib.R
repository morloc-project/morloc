q_pack <- function(n) list(n = n)
q_unpack <- function(q) { cat("unpack\n", file = stderr()); if (q$n < 1) stop("cannot send"); q$n }
mkQ <- q_pack
