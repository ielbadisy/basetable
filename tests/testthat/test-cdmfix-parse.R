test_that("#1 parsenum: decimal comma implies a dot grouping; empty grouping works", {
  expect_equal(parsenum("4,8", decimal = ","), 4.8)
  expect_equal(parsenum("1.234,5", decimal = ","), 1234.5)
  expect_equal(parsenum("4,8", decimal = ",", grouping = ""), 4.8)
  expect_equal(parsenum("1234.5", grouping = ""), 1234.5)
  expect_equal(parsenum("1,234.5"), 1234.5)
})

test_that("#2 parseint: fractional values fail instead of truncating", {
  expect_equal(parseint(c("72", "72.5", "72.0", "-3")), c(72L, NA, 72L, -3L))
  expect_error(parseint("72.5", strict = TRUE), "Parse failure")
  expect_equal(parsefailures(c("72", "72.5"), parseint)$value, "72.5")
})

test_that("#3 parsepercent: divides by 100 only with %, honours decimal", {
  expect_equal(parsepercent(c("23.9%", "0.239", "50 %", NA)), c(0.239, 0.239, 0.5, NA))
  expect_equal(parsepercent("87,5%", decimal = ","), 0.875)
  expect_error(parsepercent("abc%", strict = TRUE), "Parse failure")
})

test_that("#27 parsefailures: declared na codes are not failures", {
  x <- c("72", "ND", ".", "7x")
  f <- parsefailures(x, parseint, na = c("ND", "."))
  expect_equal(f$index, 4L)
  expect_equal(f$value, "7x")
  expect_equal(nrow(parsefailures(x, parseint)), 3L)
})

test_that("#55 parselogical: custom true/false vocabularies", {
  YES <- c("yes", "oui", "y"); NO <- c("no", "non", "n")
  x <- c("Yes", "NON", " y ", "Oui", "n", "maybe")
  expect_equal(parselogical(x, true = YES, false = NO), c(TRUE, FALSE, TRUE, TRUE, FALSE, NA))
  expect_equal(parsefailures(x, parselogical, true = YES, false = NO)$value, "maybe")
  expect_equal(parselogical(c("T", "0")), c(TRUE, FALSE))
})

test_that("#56 parsecurrency: any symbol or code, prefix or suffix", {
  expect_equal(parsecurrency(c("$1,250", "£1,250", "MAD 1,250", "1,250 USD", "US$ 1,250.50")),
               c(1250, 1250, 1250, 1250, 1250.5))
  expect_equal(parsecurrency(c("1 250,00 €", "1 250 Dhs", "-1.250,5 DH."), decimal = ","),
               c(1250, 1250, -1250.5))
  expect_equal(nrow(parsefailures(c("$1,250", "1 250 €", "MAD 1,250"), parsecurrency)), 0L)
  expect_error(parsecurrency("abc", strict = TRUE), "Parse failure")
})

test_that("#57 normalizeunicode: NFC composes and NFD decomposes Latin marks", {
  x <- c("café", "café", "Vệt", "abc", NA)
  nfc <- normalizeunicode(x)
  expect_identical(nfc[1], nfc[2])
  expect_equal(nfc[1], "café")
  expect_equal(nfc[3], "Vệt")
  expect_equal(nfc[4:5], c("abc", NA))
  nfd <- normalizeunicode(x, "NFD")
  expect_equal(nfd[1], "café")
  expect_identical(nfd[1], nfd[2])
  # canonical order: dot below (220) before circumflex (230), whatever the input order
  expect_equal(normalizeunicode(c("ệ", "ệ"), "NFD"), rep("ệ", 2))
  expect_equal(normalizeunicode("ệ"), "ệ")
  expect_equal(normalizeunicode("άx"), "άx")
})

test_that("#65 repairnames: universal is syntactic + unique, unique only dedupes", {
  d <- data.frame(1, 2, 3, 4)
  names(d) <- c("Subject ID", "Subject ID", "", "2nd")
  expect_equal(names(repairnames(d)), c("subject_id", "subject_id_1", "x", "x2nd"))
  expect_equal(names(repairnames(d, "universal")), names(repairnames(d)))
  expect_equal(names(repairnames(d, "unique")), c("Subject ID", "Subject ID_1", "x", "2nd"))
  expect_equal(names(repairnames(d, "minimal")), names(d))
})
