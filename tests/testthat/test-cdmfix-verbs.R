test_that("#7 separate: sep is fixed by default, regex with fixed = FALSE", {
  d <- data.frame(x = c("a.b", "c.d"))
  expect_equal(separate(d, "x", c("p", "q"), sep = ".")$q, c("b", "d"))
  expect_equal(separate(data.frame(x = "a1b22c"), "x", c("p", "q", "r"), "[0-9]+", fixed = FALSE)$r, "c")
})

test_that("#52 separate: extra and fill are honoured", {
  d <- data.frame(x = c("a.b.c", "d"))
  expect_warning(out <- separate(d, "x", c("p", "q"), ".", fill = "right"), "more than 2")
  expect_equal(out$q, c("b", NA))
  expect_warning(separate(d, "x", c("p", "q"), ".", extra = "drop"), "fewer than 2")
  m <- separate(d, "x", c("p", "q"), ".", extra = "merge", fill = "left")
  expect_equal(m$p, c("a", NA)); expect_equal(m$q, c("b.c", "d"))
  expect_silent(r <- separate(d, "x", c("p", "q"), ".", extra = "drop", fill = "right"))
  expect_equal(r$q, c("b", NA))
})

test_that("#8 reorderlevels: unlisted levels kept at the end", {
  out <- reorderlevels(factor(c("a", "b", "c")), c("b", "a"))
  expect_equal(levels(out), c("b", "a", "c")); expect_equal(as.character(out), c("a", "b", "c"))
})

test_that("#11 towide: factor values keep their labels", {
  l <- data.frame(id = c(1, 1, 2), k = c("u", "v", "u"), v = factor(c("lo", "hi", "hi")))
  w <- towide(l, "k", "v")
  expect_s3_class(w$u, "factor"); expect_equal(as.character(w$u), c("lo", "hi"))
  expect_equal(as.character(w$v), c("hi", NA))
  dt <- towide(data.frame(id = 1:2, k = "d", v = as.Date("2020-01-01") + 0:1), "k", "v")
  expect_s3_class(dt$d, "Date")
})

test_that("#17 invalidrows/assertrows: condition sees the caller frame", {
  d <- data.frame(v = 1:4)
  f <- function() { lim <- 2; invalidrows(d, v > lim) }
  g <- function() { lim <- 9; assertrows(d, v < lim) }
  expect_equal(f()$v, 1:2)
  expect_identical(g(), d)
})

test_that("#18 within: keeps columns named expr/data/df/env, base order", {
  d <- data.frame(a = 1:3, expr = 4:6, data = 7:9, env = 1:3, df = 1:3)
  out <- within(d, { b <- a + 1; c <- b * 2; a <- -a })
  ref <- base::within(d, { b <- a + 1; c <- b * 2; a <- -a })
  expect_equal(names(out), names(ref))
  expect_equal(as.data.frame(out), ref)
})

test_that("#25 uniques/describe: NA is not a distinct value", {
  d <- data.frame(a = c(1, NA, 1), b = c("x", NA, "y"))
  expect_equal(unname(uniques(d)), c(1L, 2L))
  ds <- describe(d)
  expect_equal(ds$distinct, c(1L, 2L)); expect_equal(ds$missing, c(1L, 1L))
})

test_that("#28 assertcomplete: blank strings count as missing", {
  d <- data.frame(a = c("x", " "), b = 1:2)
  expect_error(assertcomplete(d), "Missing values")
  expect_identical(assertcomplete(d, blank = FALSE), d)
})

test_that("#31 na = 'pass'/'fail' across the check family", {
  d <- data.frame(x = c(1, NA, 50), s = c("a", NA, "z"))
  expect_identical(assertrange(d, "x", 0, 100), d)
  expect_error(assertrange(d, "x", 0, 100, na = "fail"), "out of range")
  expect_identical(assertvalues(d, "s", c("a", "z")), d)
  expect_error(assertvalues(d, "s", c("a", "z"), na = "fail"), "not allowed")
  expect_equal(nrow(outofrange(d, "x", 0, 10)), 1L)
  expect_equal(outofrange(d, "x", 0, 10, na = "fail")$x, c(NA, 50))
  expect_equal(invalidvalues(d, "s", "a")$s, "z")
  expect_equal(invalidvalues(d, "s", "a", na = "fail")$s, c(NA, "z"))
  expect_equal(invalidrows(d, x < 10)$x, 50)
  expect_equal(invalidrows(d, x < 10, na = "fail")$x, c(NA, 50))
})

test_that("#32 colnames/rownames: base result on a matrix", {
  m <- matrix(1:4, 2)
  expect_null(colnames(m)); expect_null(rownames(m))
  m2 <- matrix(1:4, 2, dimnames = list(c("r1", "r2"), c("c1", "c2")))
  expect_equal(colnames(m2), c("c1", "c2")); expect_equal(rownames(m2), c("r1", "r2"))
  expect_equal(colnames(data.frame(a = 1, b = 2)), c("a", "b"))
})

test_that("#33 collapselevels/lump: factor in, factor out", {
  f <- factor(c("a", "b", "c", "a"))
  cl <- collapselevels(f, list(ab = c("a", "b")))
  expect_s3_class(cl, "factor"); expect_equal(levels(cl), c("ab", "c"))
  lp <- lump(f, 1)
  expect_s3_class(lp, "factor"); expect_equal(levels(lp), c("a", "Other"))
  expect_type(lump(c("a", "a", "b"), 1), "character")
})

test_that("#35 compareschema: reports classes", {
  out <- compareschema(data.frame(d = Sys.Date()), data.frame(d = 1))
  expect_equal(out$type_x, "Date"); expect_equal(out$type_y, "numeric")
})

test_that("#36 quantilegroup: tied quantiles give fewer groups with a warning", {
  x <- c(rep(1, 8), 2, 3)
  expect_warning(out <- quantilegroup(x, 4), "tied quantiles")
  expect_s3_class(out, "factor"); expect_lt(nlevels(out), 4L)
  expect_silent(quantilegroup(1:20, 4))
})

test_that("#43 samplerows: cap + warning both ways, input order kept", {
  d <- data.frame(i = 1:6, g = rep(c("a", "b"), each = 3))
  expect_warning(s <- samplerows(d, 10), "exceeds")
  expect_equal(s$i, 1:6)
  expect_warning(sg <- samplerows(d, 5, by = "g"), "exceeds")
  expect_equal(sg$i, 1:6)
  set.seed(1); s3 <- samplerows(d, 4)
  expect_false(is.unsorted(s3$i))
})

test_that("#45 replacecols: accepts a function", {
  d <- data.frame(a = c("x", "y"), b = c("u", "v"))
  expect_equal(replacecols(d, c("a", "b"), toupper)$b, c("U", "V"))
})

test_that("#46 renamecols: accepts named character vectors", {
  d <- data.frame(v = 1, w = 2)
  expect_equal(names(renamecols(d, c(V = "v")[1])), c("V", "w"))
  m <- c(A = "v", B = "w")
  expect_equal(names(renamecols(d, m)), c("A", "B"))
  expect_equal(names(renamecols(d, V = v)), c("V", "w"))
  expect_error(renamecols(d, "v"), "must be named")
})

test_that("#53 transpose: keeps column names as first column", {
  t1 <- transpose(data.frame(a = 1:2, b = 3:4))
  expect_equal(t1$column, c("a", "b")); expect_equal(names(t1), c("column", "V1", "V2"))
  t2 <- transpose(data.frame(a = 1:2, row.names = c("r1", "r2")))
  expect_equal(names(t2), c("column", "r1", "r2"))
})

test_that("#64 duplicatekeys: soft-deprecated for duplicatedkeys", {
  d <- data.frame(a = c(1, 1, 2))
  expect_warning(out <- eval(bquote(basetable::duplicatekeys(.(d), "a")), globalenv()), "duplicatedkeys")
  expect_equal(out, duplicatedkeys(d, "a"))
})

test_that("#68 assertnames: lists the missing names", {
  expect_error(assertnames(data.frame(a = 1), c("a", "zz", "yy")), "zz, yy")
})

test_that("#69 asserttype: named vector form", {
  d <- data.frame(v = 1, g = "a")
  expect_identical(asserttype(d, c(v = "numeric", g = "character")), d)
  expect_error(asserttype(d, c(v = "numeric", g = "numeric")), "`g` is character")
  expect_identical(asserttype(d, "v", "numeric"), d)
})

test_that("#70 assertcomplete: message names columns and row count", {
  d <- data.frame(a = c(1, NA, NA), b = 1:3, c = c("x", "y", NA))
  expect_error(assertcomplete(d), "2 row\\(s\\), column\\(s\\): a, c")
})
