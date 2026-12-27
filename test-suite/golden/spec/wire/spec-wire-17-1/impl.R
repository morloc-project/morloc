same <- function(x) x[!vapply(x, is.null, TRUE)]

make <- function(how) {
  switch(how,
    short = list(name = "r"),
    nested = list(name = "r", at = list(line = 1L)),
    missing = list(note = "r"),
    unknown = list(name = "r", nota = "x"),
    inner = list(name = "r", at = list(line = 1L, row = 2L)),
    twice = list(name = "r", name = "s")
  )
}
