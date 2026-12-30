test_that("file-mode where agrees with base R on text, numbers and missing values", {
  set.seed(1); n <- 2000L
  df <- data.frame(g = sample(c("a", "b"), n, TRUE), x = round(rnorm(n), 1),
                   dt = as.character(as.Date("2024-06-01") + sample(0:400, n, TRUE)))
  df$dt[1:20] <- NA; df$x[21:40] <- NA
  p <- tempfile(fileext = ".csv"); on.exit(unlink(p))
  kept <- function(w) sum(aggregate(p, by = "g", fun = "n", where = w)$n)
  for (na in c("", "NA")) {
    utils::write.csv(df, p, row.names = FALSE, na = na)
    for (op in c("<", "<=", ">", ">=", "==", "!=")) {
      f <- match.fun(op)
      expect_equal(kept(paste("dt", op, "2025-01-01")), sum(f(df$dt, "2025-01-01"), na.rm = TRUE))
      expect_equal(kept(paste("x", op, "0.5")), sum(f(df$x, 0.5), na.rm = TRUE))
    }
  }
  expect_equal(kept(c("dt >= 2025-01-01", "dt < 2025-02-01")),
               sum(df$dt >= "2025-01-01" & df$dt < "2025-02-01", na.rm = TRUE))
})

test_that("file-mode where: quoted literals are text, prefixes sort first", {
  p <- tempfile(fileext = ".csv"); on.exit(unlink(p))
  writeLines(c("g,id", "a,007", "a,7", "a,abc", "a,ab", "a,"), p)
  kept <- function(w) sum(aggregate(p, by = "g", fun = "n", where = w)$n)
  expect_equal(kept("id == '007'"), 1)
  expect_equal(kept('id == "7"'), 1)
  expect_equal(kept("id == 7"), 2)
  expect_equal(kept("id != 7"), 2)
  expect_equal(kept("id < abc"), 3)
  expect_equal(kept("id > ab"), 1)
})
