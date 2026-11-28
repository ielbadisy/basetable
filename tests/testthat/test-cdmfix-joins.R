# Join fixes found while writing the CDM book (FIXES-from-cdm-book.md).

test_that("#9 updatemerge: errors on duplicated y keys, skips NA updates by default", {
  x <- data.frame(id = 1:3, v = c(1, 2, 3))
  expect_error(updatemerge(x, data.frame(id = c(1, 1), v = 1:2), "id"), "duplicated keys")
  y <- data.frame(id = c(1, 2), v = c(10, NA))
  expect_equal(updatemerge(x, y, "id")$v, c(10, 2, 3))
  expect_equal(updatemerge(x, y, "id", na.rm = FALSE)$v, c(10, NA, 3))
})

test_that("#10 changedrows: errors on non-unique keys", {
  o <- data.frame(id = rep(1:2, 2), v = 1:4)
  n <- data.frame(id = rep(1:2, 2), v = 5:8)
  expect_error(changedrows(o, n, "id"), "`old` and `new`")
  expect_error(changedrows(o[1:2, ], n, "id"), "in `new`")
  expect_equal(nrow(changedrows(o[1:2, ], n[1:2, ], "id")), 2L)
})

test_that("#30 merge/updatemerge: na_matches = 'never' stops NA keys matching", {
  a <- data.frame(k = c(1, NA, 2), u = 1:3)
  b <- data.frame(k = c(NA, 1, 3), w = 4:6)
  expect_equal(merge(a, b, by = "k")$w, c(5L, 4L))
  expect_equal(merge(a, b, by = "k", na_matches = "never")$w, 5L)
  out <- merge(a, b, by = "k", all = TRUE, na_matches = "never")
  expect_equal(out$u, c(1L, 2L, 3L, NA, NA))
  expect_equal(out$w, c(5L, NA, NA, 6L, 4L))
  out <- merge(a, b, by = "k", all.x = TRUE, na_matches = "never")
  expect_equal(out$w, c(5L, NA, NA))
  out <- updatemerge(data.frame(id = c(1, NA), v = 1:2), data.frame(id = NA, v = 9L), "id",
                     na_matches = "never")
  expect_equal(out$v, 1:2)
})

test_that("#34 merge: by.x/by.y runs on the engine and returns a basetable", {
  a <- data.frame(k = c(3, 1, 2), u = c("c", "a", "b"))
  b <- data.frame(key = c(1, 2, 4), v = c(10, 20, 40))
  out <- merge(a, b, by.x = "k", by.y = "key", all = TRUE)
  expect_s3_class(out, "basetable")
  expect_equal(names(out), c("k", "u", "v"))
  expect_equal(out$k, c(3, 1, 2, 4))
  ref <- base::merge(a, b, by.x = "k", by.y = "key", all = TRUE)
  expect_equal(as.data.frame(merge(a, b, by.x = "k", by.y = "key", all = TRUE, sort = TRUE)),
               ref, ignore_attr = TRUE)
})

test_that("#38 difference: data frames give the row difference", {
  expect_equal(difference(c(1, 3, 6)), c(NA, 2, 3))
  out <- difference(data.frame(id = 1:3, v = 1), data.frame(id = 2, v = 1))
  expect_s3_class(out, "basetable")
  expect_equal(out$id, c(1L, 3L))
  expect_equal(difference(data.frame(id = 1:3), data.frame(id = 3, w = 0), by = "id")$id, 1:2)
})

test_that("#39 overlapmerge: duplicated y columns get a .y suffix, x rows all kept", {
  x <- data.frame(id = 1:2, s = c(1, 20), e = c(5, 30))
  y <- data.frame(id = 1, s = 2, e = 3, w = 1)
  out <- overlapmerge(x, y, "s", "e", "s", "e", by = "id")
  expect_equal(names(out), c("id", "s", "e", "s.y", "e.y", "w"))
  expect_equal(out$s.y, c(2, NA))
})

test_that("#40 rollingmerge/nearestmerge: keep the y rolling key, suffixed", {
  x <- data.frame(id = 1, t = c(5, 1))
  y <- data.frame(id = 1, t = 3, val = 9)
  out <- rollingmerge(x, y, by = c("id", "t"))
  expect_equal(names(out), c("id", "t", "t.y", "val"))
  expect_equal(out$t.y, c(3, NA))
  expect_equal(nearestmerge(x, y, by = c("id", "t"))$t.y, c(3, 3))
})

test_that("#41 rbindfill: the error lists every conflicting column", {
  a <- data.frame(a = 1, b = 1, c = 1)
  b <- data.frame(a = "x", b = "y", c = 2)
  expect_error(rbindfill(a, b), "`a`: `numeric` \\(input 1\\) vs `character` \\(input 2\\); `b`")
})

test_that("#44 merge: no common columns points to crossmerge()", {
  expect_error(merge(data.frame(a = 1), data.frame(b = 1)), "crossmerge()", fixed = TRUE)
})

test_that("#66 equalrows: without by is identical(), with by ignores row order", {
  a <- data.frame(id = 1:2, v = c("x", "y"))
  expect_false(equalrows(a, a[2:1, ]))
  expect_true(equalrows(a, a[2:1, ], by = "id"))
})

test_that("#71 merge: key-type error names merge() and the column", {
  e <- tryCatch(merge(data.frame(k = 1), data.frame(k = "1")), error = identity)
  expect_match(conditionMessage(e), "`k` is numeric in x but character in y")
  expect_identical(conditionCall(e)[[1L]], as.name("merge"))
  expect_s3_class(merge(data.frame(k = 1L), data.frame(k = 1)), "basetable")
  expect_s3_class(merge(data.frame(k = factor("a")), data.frame(k = "a")), "basetable")
})
