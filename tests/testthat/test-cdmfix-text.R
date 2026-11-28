test_that("#4 extractnum: first number only, decimal mark", {
  expect_equal(extractnum(c("2 x 500 mg", "price: -12.5 usd", "none", NA)), c(2, -12.5, NA, NA))
  expect_equal(extractnum(c("1,5 g", "10 mg"), decimal = ","), c(1.5, 10))
  expect_equal(extractnum(c("1,500 mg", "1,5 g", "2 x 500 mg", "12,345,678.5", "1,5000")),
               c(1500, 1, 2, 12345678.5, 1))
  expect_equal(extractnum(c("1.500 mg", "1,5 g", "1.234,5"), decimal = ","), c(1500, 1.5, 1234.5))
})

test_that("#5 extractbetween: delimiters are fixed by default", {
  expect_equal(extractbetween(c("x(5)y", "a(1)b(2)", "none"), "(", ")"), c("5", "1", NA))
  expect_equal(extractbetween("a<<b>>c", "<<", ">>"), "b")
  expect_equal(extractbetween("id: 42;", "[:] ", ";", fixed = FALSE), "42")
})

test_that("#6 startswith/endswith/matchestext: alternation is anchored as a whole", {
  expect_equal(startswith(c("ab", "xb"), "a|b"), c(TRUE, FALSE))
  expect_equal(endswith(c("ab", "ax"), "a|b"), c(TRUE, FALSE))
  expect_equal(matchestext(c("a", "ab", "b"), "a|b"), c(TRUE, FALSE, TRUE))
})

test_that("#37 reverse: reverses strings of a character vector, rows of a data frame", {
  expect_equal(reverse(c("abc", "", NA, "\u00e9a")), c("cba", "", NA, "a\u00e9"))
  expect_equal(reverse(data.frame(x = 1:3))$x, 3:1)
})

test_that("#42 countmatch: vectorised over patterns", {
  expect_equal(countmatch("a,b;c,d", c(",", ";")), c(2L, 1L))
  expect_equal(countmatch(c("aab", "bbb"), c("a", "b")), c(2L, 3L))
  expect_equal(countmatch(c("a.a", "a"), ".", fixed = TRUE), c(1L, 0L))
})

test_that("#47 extract: NA for non-matches, length kept", {
  expect_equal(extract(c("a1", "b", NA, "c3"), "[0-9]"), c("1", NA, NA, "3"))
})

test_that("#48 locate/locateall: start/end matrices", {
  expect_equal(locate(c("xab", "z"), "ab"), cbind(start = c(2L, NA), end = c(3L, NA)))
  la <- locateall(c("aXaX", "b"), "X")
  expect_equal(la[[1]], cbind(start = c(2L, 4L), end = c(2L, 4L)))
  expect_equal(nrow(la[[2]]), 0L)
})

test_that("#54 isurl: accepts scheme-less www.", {
  expect_equal(isurl(c("www.who.int", "https://x.org", "who.int", "www.")), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("#58 transliterate: micro sign maps to u", {
  expect_equal(transliterate("5 \u00b5g"), "5 ug")
})

test_that("#59 nearesttext/similartext: maxdist gives NA for far matches", {
  ch <- c("paracetamol", "ibuprofen")
  expect_equal(nearesttext(c("paracetmol", "zzz"), ch, maxdist = 2), c("paracetamol", NA))
  expect_equal(is.na(similartext(c("paracetmol", "zzz"), ch, maxdist = 2)), c(FALSE, TRUE))
})

test_that("#60 replacetext: all = FALSE replaces the first match only", {
  expect_equal(replacetext("aXbX", "X", "-", all = FALSE), "a-bX")
  expect_equal(replacetext("aXbX", "X", "-"), "a-b-")
})

test_that("#62 similartext: similarity score of the nearest match", {
  expect_equal(similartext(c("cat", "dog"), c("bat", "dog")), c(2 / 3, 1))
  expect_equal(nearesttext(c("cat", "dog"), c("bat", "dog")), c("bat", "dog"))
})

test_that("#63 transliterate: full ASCII map, removeaccents stays Latin only", {
  x <- c("\u0661\u0662\u0663", "\u06f4\u06f5", "10\u201320 mg", "\u201cok\u201d\u2026", "m\u00b2", "2\u00d73")
  expect_equal(transliterate(x), c("123", "45", "10-20 mg", "\"ok\"...", "m2", "2x3"))
  expect_equal(removeaccents(c("5 \u00b5g", "\u0661")), c("5 \u00b5g", "\u0661"))
})
