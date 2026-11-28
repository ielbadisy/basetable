test_that("#73 transform: columns named like a prefix of the table argument", {
  d <- data.frame(a = 1:2)
  out <- transform(d, d = 1, da = 2, dat = a)
  expect_equal(names(out), c("a", "d", "da", "dat"))
  expect_equal(out$dat, 1:2)
  expect_equal(names(formals(transform))[1L], "_data")
  expect_equal(transform(data = d, b = a)$b, 1:2)
  expect_equal(transform(d, data = 3)$data, c(3, 3))
})

test_that("#74 unmatchedkeys, matchedkeys, joinrelationship: by.x and by.y", {
  a <- data.frame(id = c(1, 2, 2, 3), v = 1:4)
  b <- data.frame(key = 2:4, id = 9)
  expect_equal(unmatchedkeys(a, b, by.x = "id", by.y = "key")$v, 1L)
  expect_equal(matchedkeys(a, b, by.x = "id", by.y = "key")$v, 2:4)
  expect_equal(joinrelationship(a, b, by.x = "id", by.y = "key"), "many-to-one")
  expect_equal(joinrelationship(a, b, by = "id"), "many-to-many")
  expect_equal(matchedkeys(a, data.frame(id = 3), by = "id")$v, 4L)
})

test_that("#75 cardinality: NA is not a value, as in uniques()", {
  d <- data.frame(z = c(1, NA, NA, 2), w = c("a", "a", NA, "b"))
  expect_equal(cardinality(d, c("z", "w")), c(z = 2, w = 2))
  expect_equal(cardinality(d, "z"), uniques(d)["z"])
  expect_equal(cardinality(d, "z", prop = TRUE), c(z = 0.5))
})

test_that("#76 aggregate (file): encoding", {
  p <- tempfile(fileext = ".csv")
  txt <- "ville,séjour\nFès,1\nFès,2\nRabat,3\n"
  writeBin(iconv(txt, "UTF-8", "latin1", toRaw = TRUE)[[1L]], p)
  out <- aggregate(p, by = "ville", value = "séjour", encoding = "latin1")
  expect_equal(out$ville, c("Fès", "Rabat"))
  expect_equal(names(out), c("ville", "séjour"))
  expect_equal(out[["séjour"]], c(3, 3))
  out <- aggregate(p, by = "ville", value = "séjour", encoding = "latin1",
                   where = "ville == Fès")
  expect_equal(out$ville, "Fès")
})

test_that("#77 aggregate: n is the number of rows in the group, NA included", {
  g <- data.frame(g = c("a", "a", "b"), x = c(1, NA, 3))
  p <- tempfile(fileext = ".csv")
  write.csv(g, p, row.names = FALSE)
  n <- c(2L, 1L)
  expect_equal(aggregate(g, by = "g", value = "x", fun = length)$x, n)
  expect_equal(aggregate(g, by = "g", value = "x", fun = length, na.rm = TRUE)$x, n)
  expect_equal(aggregate(g, by = "g", value = "x", fun = "n", na.rm = TRUE)$x, n)
  expect_equal(aggregate(g, by = "g", value = "x", fun = list(length, mean), na.rm = TRUE)$x_n, n)
  expect_equal(aggregate(p, by = "g", value = "x", fun = "n")$x, n)
  expect_equal(aggregate(p, by = "g", value = "x", fun = length, na.rm = FALSE)$x, n)
  f <- aggregate(p, by = "g", value = "x", fun = c("n", "mean"))
  expect_equal(f$x_n, n); expect_equal(f$x_mean, c(1, 3))
  f <- aggregate(p, by = "g", value = "x", fun = c("n", "mean"), na.rm = FALSE)
  expect_equal(f$x_n, n); expect_equal(f$x_mean, c(NA, 3))
  expect_equal(count(p, by = "g")$n, n)
})

test_that("#77 aggregate (file): n across threads", {
  set.seed(1)
  big <- data.frame(g = sample(1:5, 3e5, TRUE), x = replace(runif(3e5), sample(3e5, 1e4), NA))
  p <- tempfile(fileext = ".csv")
  write.csv(big, p, row.names = FALSE)
  f <- aggregate(p, by = "g", value = "x", fun = c("n", "mean"), sort = TRUE, n_threads = 4)
  m <- aggregate(big, by = "g", value = "x", fun = length)
  expect_equal(f$x_n, m$x)
  expect_equal(f$x_mean, aggregate(big, by = "g", value = "x", fun = mean, na.rm = TRUE)$x)
})

test_that("#78 semimerge, antimerge: na_matches", {
  x <- data.frame(k = c(1, NA, 3), v = 1:3)
  y <- data.frame(k = c(1, NA))
  expect_equal(semimerge(x, y, by = "k")$v, 1:2)
  expect_equal(antimerge(x, y, by = "k")$v, 3L)
  expect_equal(semimerge(x, y, by = "k", na_matches = "never")$v, 1L)
  expect_equal(antimerge(x, y, by = "k", na_matches = "never")$v, 2:3)
  expect_error(semimerge(x, y, by = "k", na_matches = "no"))
})
