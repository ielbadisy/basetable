test_that("#12 lagvalue/leadvalue: result has the length and class of x", {
  expect_identical(lagvalue(5, 2), NA_real_)
  expect_identical(leadvalue(1:3, 5), rep(NA_integer_, 3))
  expect_equal(lagvalue(1:4, 1, default = 0L), c(0L, 1:3))
  expect_equal(leadvalue(1:4, 2), c(3L, 4L, NA, NA))
  d <- as.Date("2020-01-01") + 0:2
  expect_s3_class(lagvalue(d), "Date")
  expect_equal(leadvalue(d), c(d[2:3], NA))
})

test_that("#13 cumedist: empirical CDF (SQL CUME_DIST)", {
  expect_equal(cumedist(c(1, 2, 2, 3)), c(.25, .75, .75, 1))
  expect_equal(cumedist(c(3, NA, 1)), c(1, NA, .5))
})

test_that("#14 lastby/firstby: missing order values never win by default", {
  d <- data.frame(id = c(1, 1, 2), t = as.Date(c("2020-01-01", NA, "2020-02-01")), v = 1:3)
  expect_equal(lastby(d, "id", order = "t")$v, c(1L, 3L))
  expect_equal(firstby(d, "id", order = "t")$v, c(1L, 3L))
  expect_equal(sort(lastby(d, "id", order = "t", na.last = TRUE)$v), 2:3)
  expect_equal(firstby(d, "id", order = "t", na.last = FALSE)$v, 2:3)
})

test_that("#19 transform: a column named like a prefix of `data` is a new column", {
  df <- data.frame(a = 1:2)
  expect_equal(transform(df, d = 1)$d, c(1, 1))
  out <- transform(df, da = a + 1, b = 2, .keep = FALSE)
  expect_equal(names(out), c("da", "b"))
  expect_equal(transform(data = df, d = a)$d, 1:2)
  expect_equal(transform(df, dat = sum(a), by = "a")$dat, 1:2)
})

test_that("#20 summarytab: Missing out of the test, no -0.0, numeric by sorted", {
  s <- data.frame(g = c(10, 2, 2, 10, 10, 2), x = c("a", "b", NA, "a", "b", NA),
                  y = c(-0.01, 0.01, -0.02, 0.02, -0.03, 0))
  out <- summarytab(s, by = "g", p_value = TRUE)
  expect_equal(names(out)[3:4], c("2", "10"))
  keep <- !is.na(s$x)
  p <- suppressWarnings(chisq.test(table(s$x[keep], s$g[keep]))$p.value)
  expect_equal(out$p_value[1], format.pval(p, digits = 3, eps = 0.001))
  expect_false(any(grepl("-0.0", unlist(out), fixed = TRUE)))
  expect_equal(bt_summarytab_number(-0.04, 1), "0.0")
})

test_that("#21 aggregate and transform(by=): min/max keep Date and POSIXct", {
  d <- data.frame(g = c(1, 1, 2), t = as.Date(c("2020-01-01", "2020-03-01", "2020-02-01")))
  d$p <- as.POSIXct(d$t, tz = "UTC")
  out <- aggregate(d, "g", fun = max)
  expect_equal(out$t, as.Date(c("2020-03-01", "2020-02-01")))
  expect_equal(out$p, as.POSIXct(c("2020-03-01", "2020-02-01"), tz = "UTC"))
  expect_equal(aggregate(d, "g", "t", fun = min)$t, as.Date(c("2020-01-01", "2020-02-01")))
  tr <- transform(d, m = max(t), by = "g")
  expect_equal(tr$m, as.Date(c("2020-03-01", "2020-03-01", "2020-02-01")))
  expect_s3_class(transform(d, f = factor(g), by = "g")$f, "factor")
})

test_that("#22 rowfirst/rowlast: keep the common class", {
  d <- data.frame(a = as.Date(c(NA, "2020-01-01")), b = as.Date(c("2021-01-01", NA)))
  expect_equal(rowfirst(d, na.rm = TRUE), as.Date(c("2021-01-01", "2020-01-01")))
  expect_equal(rowlast(d, na.rm = TRUE), as.Date(c("2021-01-01", "2020-01-01")))
  expect_equal(rowlast(d), d$b)
  expect_equal(rowfirst(data.frame(x = c(NA, 2), y = c(1, 3)), na.rm = TRUE), c(1, 2))
  expect_type(rowfirst(data.frame(x = 1, y = "a")), "character")
})

test_that("#23 addmonths/addyears: NA n gives NA", {
  d <- as.Date(c("2020-01-31", "2020-02-29"))
  expect_equal(addmonths(d[1], NA), as.Date(NA))
  expect_equal(addyears(d, c(1, NA)), as.Date(c("2021-01-31", NA)))
})

test_that("#24 aggregate: min/max on character dates says to parse first", {
  d <- data.frame(g = 1:2, s = c("2020-01-01", "2020-02-01"))
  expect_error(aggregate(d, "g", "s", fun = max), "parsedate")
})

test_that("#26 freq/propcount: na.rm, missing rows last", {
  f <- data.frame(x = c(NA, "a", "b", "a"))
  out <- freq(f, "x", prop = TRUE)
  expect_true(is.na(out$x[3])); expect_equal(out$prop, c(.5, .25, .25))
  expect_equal(freq(f, "x", prop = TRUE, na.rm = TRUE)$prop, c(2, 1) / 3)
  pc <- propcount(f, "x")
  expect_equal(pc$x, c("a", "b", NA))
  expect_equal(propcount(f, "x", na.rm = TRUE)$prop, c(2, 1) / 3)
})

test_that("#29 cumavg: na.rm skips missing values", {
  expect_equal(cumavg(c(1, NA, 3)), c(1, NA, NA))
  expect_equal(cumavg(c(NA, 1, NA, 3), na.rm = TRUE), c(NA, 1, 1, 2))
})

test_that("#49 week/floordate: shared week_start, Monday by default", {
  d <- as.Date(c("2024-01-07", "2024-01-08", "2023-12-31"))
  expect_equal(week(d), as.integer(format(d, "%W")))
  expect_equal(week(d, week_start = 7), as.integer(format(d, "%U")))
  expect_equal(floordate(d, "week"), as.Date(c("2024-01-01", "2024-01-08", "2023-12-25")))
  expect_equal(floordate(d, "week", week_start = 7), as.Date(c("2024-01-07", "2024-01-07", "2023-12-31")))
  expect_true(all(week(floordate(d, "week")) == week(d)))
})

test_that("#61 cumcount: soft-deprecated in favour of rownumber", {
  expect_warning(eval(quote(basetable::cumcount(1:3)), globalenv()), "rownumber")
  expect_equal(suppressWarnings(cumcount(c("a", "b"))), rownumber(c("a", "b")))
})

test_that("#67 percentrank: (rank - 1) / (n - 1)", {
  expect_equal(percentrank(c(10, 20, 20, 30)), c(0, 1 / 3, 1 / 3, 1))
  expect_equal(percentrank(c(2, NA, 1)), c(1, NA, 0))
})

test_that("#51 aggregate in memory: several funs as list or vector, length as n", {
  d <- data.frame(g = c(2, 1, 1), x = 1:3, y = c(4, NA, 6))
  out <- aggregate(d, "g", fun = list(mean, length))
  expect_equal(names(out), c("g", "x_mean", "x_n", "y_mean", "y_n"))
  expect_equal(out$x_mean, c(2.5, 1)); expect_equal(out$y_n, c(2L, 1L))
  out <- aggregate(d, "g", "y", fun = c("mean", "max"), na.rm = TRUE)
  expect_equal(out$y_mean, c(6, 4)); expect_equal(out$y_max, c(6, 4))
  out <- aggregate(d, "g", "x", fun = list(med = median, mean), sort = FALSE)
  expect_equal(names(out), c("g", "x_med", "x_mean")); expect_equal(out$x_med, out$x_mean)
  expect_equal(aggregate(d, "g", "x", fun = "length")$x, aggregate(d, "g", "x", fun = "n")$x)
  p <- tempfile(fileext = ".csv"); write.csv(d, p, row.names = FALSE)
  f <- list(mean, length)
  expect_equal(names(aggregate(p, "g", fun = f)), names(aggregate(d, "g", fun = f)))
})
