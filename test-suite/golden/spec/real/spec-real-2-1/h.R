rmap <- function(f, xs) vapply(xs, f, "")
rwrap <- function(s) paste0("r(", s, ")")
rshow <- function(x) paste0("R", format(x))
rfold <- function(f, x, ys) { for (y in ys) x <- f(x, y); x }
radd <- function(x, y) x + y
rnote <- function(x) paste0("note", format(x))
