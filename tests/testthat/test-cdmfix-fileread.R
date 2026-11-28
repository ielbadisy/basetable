csv <- function(lines) { p <- tempfile(fileext = ".csv"); writeLines(lines, p); p }

test_that("#15 aggregate (file): quoted fields parse", {
  p <- csv(c("g,m,v", '"Male",M,135', '"Female","xxxxxxxxxx",259'))
  out <- aggregate(p, by = "g", value = "v", fun = "sum")
  expect_equal(out$g, c("Female", "Male"))
  expect_equal(out$v, c(259, 135))
  q <- csv(c("g,v", '"a,b",1', '"a,b",2', '"c ""d""",5'))
  out <- aggregate(q, by = "g", value = "v", fun = "sum")
  expect_equal(out$g, c("a,b", 'c "d"'))
  expect_equal(out$v, c(3, 5))
})

test_that("#16 aggregate (file): leading zeros kept in keys", {
  p <- csv(c("id,v", "007,1", "007,2", "010,5"))
  out <- aggregate(p, by = "id", value = "v", fun = "sum")
  expect_identical(out$id, c("007", "010"))
  expect_equal(out$v, c(3, 5))
  out <- aggregate(p, by = "id", value = "v", fun = "sum", col_types = c(id = "integer"))
  expect_identical(out$id, c(7L, 10L))
  q <- csv(c("id,v", "7,1", "10,2"))
  expect_identical(aggregate(q, by = "id", value = "v", col_types = c(id = "character"))$id,
                   c("10", "7"))
  expect_identical(count(p, by = "id")$id, c("007", "010"))
})

test_that("#50 btread: encoding, and col_select by name with header = FALSE", {
  p <- tempfile(fileext = ".csv")
  writeBin(c(charToRaw("nom,v\n"), as.raw(c(0x63, 0x61, 0x66, 0xe9)), charToRaw(",1\n")), p)
  x <- btread(p, encoding = "latin1")
  expect_identical(x$nom, "café")
  expect_true(validUTF8(x$nom))
  expect_false(validUTF8(btread(p)$nom))
  h <- csv(c("1,x,3", "4,y,6"))
  x <- btread(h, header = FALSE, col_names = c("a", "b", "c"), col_select = c("c", "a"))
  expect_named(x, c("a", "c"))
  expect_equal(x$c, c(3L, 6L))
  x <- btread(h, header = FALSE, col_names = c("a", "b", "c"), col_types = c(a = "character"))
  expect_identical(x$a, c("1", "4"))
})

test_that("#51 aggregate (file): honours sort and memory-mode fun forms", {
  p <- csv(c("g,v", "c,1", "a,2", "b,3", "a,4"))
  expect_equal(aggregate(p, by = "g", value = "v")$g, c("a", "b", "c"))
  expect_setequal(aggregate(p, by = "g", value = "v", sort = FALSE)$g, c("a", "b", "c"))
  mem <- aggregate(btread(p), by = "g", value = "v", fun = mean)
  fil <- aggregate(p, by = "g", value = "v", fun = mean)
  expect_equal(fil$v, mem$v)
  expect_equal(aggregate(p, by = "g", value = "v", fun = "length")$v, c(2, 1, 1))
  out <- aggregate(p, by = "g", value = "v", fun = list(mean, sd, length))
  expect_named(out, c("g", "v_mean", "v_sd", "v_n"))
  expect_equal(out$v_sd, c(sd(c(2, 4)), NA, NA))
  expect_error(aggregate(p, by = "g", value = "v", fun = median), "file mode supports")
})
