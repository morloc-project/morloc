AU1 <- .__morloc$morloc_schema_table(list(list("au1", NULL)))[[1]]

u64_bytes <- function(x) {
  as.raw(sapply(0:7, function(i) (x %/% 256^i) %% 256))
}

probe <- function(size, data) {
  size <- as.numeric(size)
  data <- as.numeric(data)
  p <- .__morloc$morloc_put_value(c(1L, 2L, 3L), AU1)
  if (as.integer(p[14]) != 0) return("not inline")
  off <- sum(as.integer(p[21:24]) * 256^(0:3))
  base <- 32 + off
  if (size >= 0) p[(base + 1):(base + 8)] <- u64_bytes(size)
  if (data >= 0) p[(base + 9):(base + 16)] <- u64_bytes(data)
  tryCatch(
    paste("ok", length(.__morloc$morloc_get_value(p, AU1))),
    error = function(e) "refused"
  )
}
