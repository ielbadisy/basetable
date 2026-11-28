# Canonical composition pairs for Latin letters (Latin-1 Supplement, Latin Extended-A/B and
# Latin Extended Additional), as "mark:base-composed,..." in hex code points. Base R has no
# Unicode normalizer and the package imports none, so normalizeunicode() works from this table;
# characters outside it pass through unchanged.
BT_NFC_PAIRS <- c(
  "300:41-c0,45-c8,49-cc,4f-d2,55-d9,61-e0,65-e8,69-ec,6f-f2,75-f9,dc-1db,fc-1dc,4e-1f8",
  "300:6e-1f9,112-1e14,113-1e15,14c-1e50,14d-1e51,57-1e80,77-1e81,c2-1ea6,e2-1ea7",
  "300:102-1eb0,103-1eb1,ca-1ec0,ea-1ec1,d4-1ed2,f4-1ed3,1a0-1edc,1a1-1edd,1af-1eea",
  "300:1b0-1eeb,59-1ef2,79-1ef3",
  "301:41-c1,45-c9,49-cd,4f-d3,55-da,59-dd,61-e1,65-e9,69-ed,6f-f3,75-fa,79-fd,43-106",
  "301:63-107,4c-139,6c-13a,4e-143,6e-144,52-154,72-155,53-15a,73-15b,5a-179,7a-17a",
  "301:dc-1d7,fc-1d8,47-1f4,67-1f5,c5-1fa,e5-1fb,c6-1fc,e6-1fd,d8-1fe,f8-1ff,c7-1e08",
  "301:e7-1e09,112-1e16,113-1e17,cf-1e2e,ef-1e2f,4b-1e30,6b-1e31,4d-1e3e,6d-1e3f",
  "301:d5-1e4c,f5-1e4d,14c-1e52,14d-1e53,50-1e54,70-1e55,168-1e78,169-1e79,57-1e82",
  "301:77-1e83,c2-1ea4,e2-1ea5,102-1eae,103-1eaf,ca-1ebe,ea-1ebf,d4-1ed0,f4-1ed1",
  "301:1a0-1eda,1a1-1edb,1af-1ee8,1b0-1ee9",
  "302:41-c2,45-ca,49-ce,4f-d4,55-db,61-e2,65-ea,69-ee,6f-f4,75-fb,43-108,63-109,47-11c",
  "302:67-11d,48-124,68-125,4a-134,6a-135,53-15c,73-15d,57-174,77-175,59-176,79-177",
  "302:5a-1e90,7a-1e91,1ea0-1eac,1ea1-1ead,1eb8-1ec6,1eb9-1ec7,1ecc-1ed8,1ecd-1ed9",
  "303:41-c3,4e-d1,4f-d5,61-e3,6e-f1,6f-f5,49-128,69-129,55-168,75-169,56-1e7c,76-1e7d",
  "303:c2-1eaa,e2-1eab,102-1eb4,103-1eb5,45-1ebc,65-1ebd,ca-1ec4,ea-1ec5,d4-1ed6",
  "303:f4-1ed7,1a0-1ee0,1a1-1ee1,1af-1eee,1b0-1eef,59-1ef8,79-1ef9",
  "304:41-100,61-101,45-112,65-113,49-12a,69-12b,4f-14c,6f-14d,55-16a,75-16b,dc-1d5",
  "304:fc-1d6,c4-1de,e4-1df,226-1e0,227-1e1,c6-1e2,e6-1e3,1ea-1ec,1eb-1ed,d6-22a,f6-22b",
  "304:d5-22c,f5-22d,22e-230,22f-231,59-232,79-233,47-1e20,67-1e21,1e36-1e38,1e37-1e39",
  "304:1e5a-1e5c,1e5b-1e5d",
  "306:41-102,61-103,45-114,65-115,47-11e,67-11f,49-12c,69-12d,4f-14e,6f-14f,55-16c",
  "306:75-16d,228-1e1c,229-1e1d,1ea0-1eb6,1ea1-1eb7",
  "307:43-10a,63-10b,45-116,65-117,47-120,67-121,49-130,5a-17b,7a-17c,41-226,61-227",
  "307:4f-22e,6f-22f,42-1e02,62-1e03,44-1e0a,64-1e0b,46-1e1e,66-1e1f,48-1e22,68-1e23",
  "307:4d-1e40,6d-1e41,4e-1e44,6e-1e45,50-1e56,70-1e57,52-1e58,72-1e59,53-1e60,73-1e61",
  "307:15a-1e64,15b-1e65,160-1e66,161-1e67,1e62-1e68,1e63-1e69,54-1e6a,74-1e6b,57-1e86",
  "307:77-1e87,58-1e8a,78-1e8b,59-1e8e,79-1e8f,17f-1e9b",
  "308:41-c4,45-cb,49-cf,4f-d6,55-dc,61-e4,65-eb,69-ef,6f-f6,75-fc,79-ff,59-178,48-1e26",
  "308:68-1e27,d5-1e4e,f5-1e4f,16a-1e7a,16b-1e7b,57-1e84,77-1e85,58-1e8c,78-1e8d",
  "308:74-1e97",
  "309:41-1ea2,61-1ea3,c2-1ea8,e2-1ea9,102-1eb2,103-1eb3,45-1eba,65-1ebb,ca-1ec2",
  "309:ea-1ec3,49-1ec8,69-1ec9,4f-1ece,6f-1ecf,d4-1ed4,f4-1ed5,1a0-1ede,1a1-1edf",
  "309:55-1ee6,75-1ee7,1af-1eec,1b0-1eed,59-1ef6,79-1ef7",
  "30a:41-c5,61-e5,55-16e,75-16f,77-1e98,79-1e99",
  "30b:4f-150,6f-151,55-170,75-171",
  "30c:43-10c,63-10d,44-10e,64-10f,45-11a,65-11b,4c-13d,6c-13e,4e-147,6e-148,52-158",
  "30c:72-159,53-160,73-161,54-164,74-165,5a-17d,7a-17e,41-1cd,61-1ce,49-1cf,69-1d0",
  "30c:4f-1d1,6f-1d2,55-1d3,75-1d4,dc-1d9,fc-1da,47-1e6,67-1e7,4b-1e8,6b-1e9,1b7-1ee",
  "30c:292-1ef,6a-1f0,48-21e,68-21f",
  "30f:41-200,61-201,45-204,65-205,49-208,69-209,4f-20c,6f-20d,52-210,72-211,55-214",
  "30f:75-215",
  "311:41-202,61-203,45-206,65-207,49-20a,69-20b,4f-20e,6f-20f,52-212,72-213,55-216",
  "311:75-217",
  "31b:4f-1a0,6f-1a1,55-1af,75-1b0",
  "323:42-1e04,62-1e05,44-1e0c,64-1e0d,48-1e24,68-1e25,4b-1e32,6b-1e33,4c-1e36,6c-1e37",
  "323:4d-1e42,6d-1e43,4e-1e46,6e-1e47,52-1e5a,72-1e5b,53-1e62,73-1e63,54-1e6c,74-1e6d",
  "323:56-1e7e,76-1e7f,57-1e88,77-1e89,5a-1e92,7a-1e93,41-1ea0,61-1ea1,45-1eb8,65-1eb9",
  "323:49-1eca,69-1ecb,4f-1ecc,6f-1ecd,1a0-1ee2,1a1-1ee3,55-1ee4,75-1ee5,1af-1ef0",
  "323:1b0-1ef1,59-1ef4,79-1ef5",
  "324:55-1e72,75-1e73",
  "325:41-1e00,61-1e01",
  "326:53-218,73-219,54-21a,74-21b",
  "327:43-c7,63-e7,47-122,67-123,4b-136,6b-137,4c-13b,6c-13c,4e-145,6e-146,52-156",
  "327:72-157,53-15e,73-15f,54-162,74-163,45-228,65-229,44-1e10,64-1e11,48-1e28,68-1e29",
  "328:41-104,61-105,45-118,65-119,49-12e,69-12f,55-172,75-173,4f-1ea,6f-1eb",
  "32d:44-1e12,64-1e13,45-1e18,65-1e19,4c-1e3c,6c-1e3d,4e-1e4a,6e-1e4b,54-1e70,74-1e71",
  "32d:55-1e76,75-1e77",
  "32e:48-1e2a,68-1e2b",
  "330:45-1e1a,65-1e1b,49-1e2c,69-1e2d,55-1e74,75-1e75",
  "331:42-1e06,62-1e07,44-1e0e,64-1e0f,4b-1e34,6b-1e35,4c-1e3a,6c-1e3b,4e-1e48,6e-1e49",
  "331:52-1e5e,72-1e5f,54-1e6e,74-1e6f,5a-1e94,7a-1e95,68-1e96"
)

# Canonical combining classes of the marks above that are not 230 (above); other marks in
# U+0300-U+036F are treated as 230.
BT_CCC <- c("31b" = 216, "323" = 220, "324" = 220, "325" = 220, "326" = 220, "327" = 202,
            "328" = 202, "32d" = 220, "32e" = 220, "330" = 220, "331" = 220)

bt_nfc_table <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      p <- strsplit(sub("^[^:]+:", "", BT_NFC_PAIRS), ",")
      m <- strtoi(rep(sub(":.*", "", BT_NFC_PAIRS), lengths(p)), 16L)
      bc <- matrix(strtoi(unlist(strsplit(unlist(p), "-")), 16L), ncol = 2L, byrow = TRUE)
      tab <<- list(base = bc[, 1L], mark = m, comp = bc[, 2L], key = bc[, 1L] * 4096 + m)
    }
    tab
  }
})

bt_ccc <- function(cp) {
  cc <- BT_CCC[as.character(as.hexmode(cp))]
  ifelse(is.na(cc), ifelse(cp >= 0x300 & cp <= 0x36f, 230, 0), cc)
}

# Full canonical decomposition, then canonical ordering of each run of marks.
bt_nfd_cp <- function(cp, t) {
  while (any(i <- !is.na(j <- match(cp, t$comp)))) {
    l <- as.list(cp)
    l[i] <- Map(c, t$base[j[i]], t$mark[j[i]])
    cp <- unlist(l)
  }
  cc <- bt_ccc(cp)
  if (any(cc > 0)) {
    run <- cumsum(cc == 0)
    cp <- cp[order(run, cc, seq_along(cp))]
  }
  cp
}

# Canonical composition (UAX #15): a mark joins the last starter unless blocked.
bt_nfc_cp <- function(cp, t) {
  cp <- bt_nfd_cp(cp, t)
  cc <- bt_ccc(cp)
  out <- cp[1L]; s <- 1L; last <- if (cc[1L]) 256 else 0
  for (k in seq_along(cp)[-1L]) {
    j <- match(out[s] * 4096 + cp[k], t$key)
    if (!is.na(j) && (last < cc[k] || last == 0)) {
      out[s] <- t$comp[j]
    } else {
      out <- c(out, cp[k])
      if (cc[k] == 0) s <- length(out)
      last <- cc[k]
    }
  }
  out
}

bt_normalize_unicode <- function(x, form = "NFC") {
  x <- enc2utf8(as.character(x))
  t <- bt_nfc_table()
  f <- if (form == "NFC") bt_nfc_cp else bt_nfd_cp
  i <- which(!is.na(x) & is.na(iconv(x, "UTF-8", "ASCII")))
  x[i] <- vapply(x[i], \(s) intToUtf8(f(utf8ToInt(s), t)), character(1), USE.NAMES = FALSE)
  x
}
