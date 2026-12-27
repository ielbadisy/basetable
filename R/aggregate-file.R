#' Grouped aggregation straight off a delimited file
#'
#' A fused one-pass group-by: [btread()]'s reader machinery
#' (memory map, parallel row index) is used to scan the file once, extracting
#' only the grouping and value fields, grouping, and reducing. The grouping and
#' value columns are never materialised as R vectors, so on a wide file this is
#' typically 2-3x faster end-to-end than reading the whole file and grouping it.
#'
#' @param file Path to a delimited text file (`.gz` supported).
#' @param by Character vector of grouping column names (or 1-based positions).
#' @param value Character vector of numeric column names to aggregate (or
#'   positions). Defaults to every column not in `by`.
#' @param fun One or more of `"sum"`, `"mean"`, `"var"`, `"sd"`, `"min"`,
#'   `"max"`, `"n"` (`"length"` is an alias of `"n"`), or the matching
#'   functions (`mean`, `list(mean, sd)`). With several, output columns are
#'   named `<value>_<fun>`.
#' @param where Optional character vector of simple row filters applied *in the
#'   same pass* (predicate pushdown), each `"<col> <op> <literal>"` with `op`
#'   one of `< <= > >= == !=`. All are AND-ed. A quoted literal is compared as
#'   text (`"id == '007'"`), an unquoted number as a number. Text is ordered by
#'   bytes (C locale), so ISO dates compare correctly. Missing values never pass.
#' @param na.rm Logical; drop `NA` values before reducing.
#' @param delim,quote,comment,header,skip,n_max,na See [btread()].
#' @param n_threads Worker threads.
#' @param as Return `"data.frame"` (default) or `"basetable"`.
#' @param sort Logical; order rows by the `by` columns.
#' @param col_types Optional named character vector giving the type of `by`
#'   columns (`"character"`, `"integer"`, `"double"`); others are guessed from
#'   a row sample. Integer-like keys with leading zeros (`"007"`) are guessed
#'   as character.
#' @param encoding Encoding of the file, as in [btread()]: names and character
#'   keys are converted to UTF-8, and `where` text literals are matched in the
#'   file's encoding.
#'
#' @return A data.frame: the `by` columns, then one column per
#'   `value` x `fun`. The `"n"` reducer counts the rows of each group,
#'   missing values included, so it never depends on `na.rm`.
#' @noRd
#' @examples
#' p <- tempfile(fileext = ".csv")
#' write.csv(data.frame(g = rep(letters[1:3], 4), x = 1:12), p, row.names = FALSE)
#' aggregate_from_file(p, by = "g", value = "x", fun = c("sum", "mean"))
aggregate_from_file <- function(file,
                         by,
                         value = NULL,
                         fun = "sum",
                         where = NULL,
                         na.rm = TRUE,
                         delim = NULL,
                         quote = "\"",
                         comment = "",
                         header = TRUE,
                         skip = 0,
                         n_max = Inf,
                         na = c("NA", ""),
                         n_threads = bt_default_threads(),
                         as = c("data.frame", "basetable"),
                         sort = FALSE,
                         col_types = NULL,
                         encoding = "UTF-8") {
  as <- match.arg(as)
  stopifnot(length(file) == 1L, is.character(file))
  file <- path.expand(file)
  if (!file.exists(file)) stop("aggregate_from_file: file not found: ", file, call. = FALSE)
  if (grepl("\\.gz$", file, ignore.case = TRUE)) {
    file <- bt_gunzip_to_tmp(file); on.exit(unlink(file), add = TRUE)
  }

  valid <- c("sum", "mean", "var", "sd", "min", "max", "n")
  fun <- bt_file_funs(fun)
  if (!all(fun %in% valid))
    stop("aggregate_from_file: fun must be one of ", paste(valid, collapse = ", "), call. = FALSE)

  delim_chr <- if (is.null(delim)) "" else if (identical(delim, "\t")) "\\t" else as.character(delim)
  comment <- if (is.null(comment) || !nzchar(comment)) "" else substr(comment, 1L, 1L)
  n_max <- if (is.infinite(n_max)) NULL else as.numeric(n_max)

  recode <- !toupper(encoding) %in% c("UTF-8", "UTF8")
  peek <- bt_peek_sample(file, delim_chr, quote, skip, header, comment, n = 200L, encoding)
  hdr  <- peek$names
  if (identical(delim_chr, "")) delim_chr <- peek$sep

  resolve <- function(x) {
    if (is.numeric(x)) as.integer(x)
    else {
      m <- match(x, hdr)
      if (anyNA(m)) stop("aggregate_from_file: unknown column(s): ",
                         paste(x[is.na(m)], collapse = ", "), call. = FALSE)
      m
    }
  }
  by_idx <- resolve(by)
  only_n <- all(fun == "n")
  if (is.null(value)) {
    value_idx <- if (only_n) by_idx[1] else setdiff(seq_along(hdr), by_idx)
  } else value_idx <- resolve(value)
  if (!length(value_idx)) stop("aggregate_from_file: no value columns", call. = FALSE)

  # predicate pushdown: parse "<col> <op> <literal>"
  w_col <- integer(0); w_op <- integer(0); w_kind <- integer(0)
  w_dval <- numeric(0); w_sval <- character(0)
  if (!is.null(where) && length(where)) {
    ops <- c("<=", ">=", "==", "!=", "<", ">")
    code <- c(`<` = 0L, `<=` = 1L, `>` = 2L, `>=` = 3L, `==` = 4L, `!=` = 5L)
    for (w in where) {
      m <- regmatches(w, regexec(
        "^\\s*(\\S+?)\\s*(<=|>=|==|!=|<|>)\\s*(.+?)\\s*$", w))[[1]]
      if (length(m) != 4L) stop("aggregate_from_file: cannot parse where clause: ", w, call. = FALSE)
      col <- resolve(m[2]); op <- code[[m[3]]]
      lit <- m[4]
      quoted <- grepl("^([\"']).*\\1$", lit)      # a quoted literal is text: "007" is a code, not 7
      if (quoted) lit <- substr(lit, 2L, nchar(lit) - 1L)
      if (recode) lit <- iconv(lit, "UTF-8", encoding)
      num <- if (quoted) NA_real_ else suppressWarnings(as.numeric(lit))
      w_col  <- c(w_col, col)
      w_op   <- c(w_op, op)
      if (is.na(num)) { w_kind <- c(w_kind, 2L); w_dval <- c(w_dval, NA_real_); w_sval <- c(w_sval, lit) }
      else            { w_kind <- c(w_kind, 0L); w_dval <- c(w_dval, num);     w_sval <- c(w_sval, NA_character_) }
    }
  }

  kinds <- c(integer = 0L, double = 1L, character = 2L)
  by_kind <- vapply(by_idx, function(j) {
    if (hdr[j] %in% names(col_types)) return(kinds[[col_types[[hdr[j]]]]])
    col <- peek$sample[[j]]
    col <- col[!is.na(col) & nzchar(col)]
    if (!length(col)) return(2L)                       # all-missing -> string
    if (any(grepl("^[+-]?0[0-9]", col))) return(2L)    # "007" is a code, not 7
    if (all(grepl("^[+-]?[0-9]+$", col)) &&
        all(abs(suppressWarnings(as.numeric(col))) < 2^31)) 0L
    else if (!anyNA(suppressWarnings(as.numeric(col)))) 1L
    else 2L
  }, integer(1))

  out <- .Call(bt_agg_,
               file, delim_chr, substr(quote, 1L, 1L), comment,
               isTRUE(header), as.numeric(skip), n_max, as.character(na),
               as.integer(n_threads),
               as.integer(by_idx), as.integer(by_kind),
               hdr[by_idx],
               as.integer(value_idx), hdr[value_idx],
               fun, isTRUE(na.rm),
               as.integer(w_col), as.integer(w_op), as.integer(w_kind),
               as.numeric(w_dval), as.character(w_sval))

  # count columns are whole numbers -> return integer where it fits
  nk <- length(by_idx); nvv <- length(value_idx); nff <- length(fun)
  for (fi in which(fun == "n")) for (v in seq_len(nvv)) {
    j <- nk + (v - 1L) * nff + fi
    if (j <= length(out) && is.numeric(out[[j]]) && max(out[[j]], 0) < 2147483647)
      out[[j]] <- as.integer(out[[j]])
  }
  if (recode) for (j in which(vapply(out, is.character, logical(1))))
    out[[j]] <- iconv(out[[j]], encoding, "UTF-8")
  if (only_n && is.null(value)) names(out)[length(out)] <- "n"
  if (isTRUE(sort) && nk) {
    out <- bt_as_data_frame(bt_engine_order(out, by = names(out)[seq_len(nk)]))
    row.names(out) <- NULL
  }

  if (as == "basetable") {
    out <- bt_as_data_table(out)
  }
  out
}

# fun as strings, functions or a list of functions -> native reducer names
bt_file_funs <- function(fun) {
  if (is.function(fun)) fun <- list(fun)
  nm <- vapply(as.list(fun), \(f) {
    r <- if (is.character(f)) f else bt_aggregate_fun_name(NULL, f)
    if (is.null(r)) stop("aggregate: file mode supports only sum, mean, var, sd, min, max, ",
                         "length/n", call. = FALSE)
    r
  }, character(1))
  replace(nm, nm == "length", "n")
}

#' Count rows per group straight off a delimited file
#'
#' One-pass grouped row count. Equivalent to
#' `aggregate_from_file(file, by, fun = "n")` with an `n` column.
#'
#' @inheritParams aggregate_from_file
#' @return A data.frame: the `by` columns and an `n` count.
#' @noRd
#' @examples
#' p <- tempfile(fileext = ".csv")
#' write.csv(data.frame(g = rep(letters[1:3], 4)), p, row.names = FALSE)
#' count_from_file(p, by = "g")
count_from_file <- function(file, by, where = NULL, delim = NULL, quote = "\"",
                     comment = "", header = TRUE, skip = 0, n_max = Inf,
                     na = c("NA", ""), n_threads = bt_default_threads(),
                     as = c("data.frame", "basetable"), col_types = NULL) {
  aggregate_from_file(file, by = by, value = NULL, fun = "n", where = where,
               na.rm = TRUE, delim = delim, quote = quote, comment = comment,
               header = header, skip = skip, n_max = n_max, na = na,
               n_threads = n_threads, as = match.arg(as), col_types = col_types)
}

#' Distinct key combinations straight off a delimited file
#'
#' One-pass unique combinations of `cols` (like `unique(x, by = cols)` but
#' keeping only `cols`).
#'
#' @inheritParams aggregate_from_file
#' @param cols Columns whose distinct combinations to return.
#' @return A data.frame of the distinct combinations.
#' @noRd
distinct_from_file <- function(file, cols, where = NULL, delim = NULL, quote = "\"",
                        comment = "", header = TRUE, skip = 0, n_max = Inf,
                        na = c("NA", ""), n_threads = bt_default_threads(),
                        as = c("data.frame", "basetable")) {
  out <- count_from_file(file, by = cols, where = where, delim = delim, quote = quote,
                  comment = comment, header = header, skip = skip, n_max = n_max,
                  na = na, n_threads = n_threads, as = "data.frame")
  out[["n"]] <- NULL
  if (match.arg(as) == "basetable") out <- bt_as_data_table(out)
  out
}

#' Frequency table straight off a delimited file
#'
#' One-pass grouped counts plus proportions.
#'
#' @inheritParams aggregate_from_file
#' @param sort Logical; order rows by descending count.
#' @return A data.frame: the `by` columns, `n`, and `prop`.
#' @noRd
freq_from_file <- function(file, by, where = NULL, sort = TRUE, delim = NULL,
                    quote = "\"", comment = "", header = TRUE, skip = 0,
                    n_max = Inf, na = c("NA", ""),
                    n_threads = bt_default_threads(),
                    as = c("data.frame", "basetable")) {
  out <- count_from_file(file, by = by, where = where, delim = delim, quote = quote,
                  comment = comment, header = header, skip = skip, n_max = n_max,
                  na = na, n_threads = n_threads, as = "data.frame")
  out[["prop"]] <- out[["n"]] / sum(out[["n"]])
  if (isTRUE(sort)) out <- bt_engine_order(out, by = "n", decreasing = TRUE)
  row.names(out) <- NULL
  if (match.arg(as) == "basetable") out <- bt_as_data_table(out)
  out
}

# read header + a small row sample for name resolution and key-type inference
bt_peek_sample <- function(file, delim_chr, quote, skip, header, comment, n = 200L,
                           encoding = "UTF-8") {
  con <- file(file, "rt"); on.exit(close(con))
  raw <- readLines(con, n = skip + n + 1L, warn = FALSE)
  if (!toupper(encoding) %in% c("UTF-8", "UTF8")) raw <- iconv(raw, encoding, "UTF-8")
  if (skip > 0) raw <- raw[-seq_len(skip)]
  if (nzchar(comment)) raw <- raw[!startsWith(raw, comment)]
  if (!length(raw)) return(list(names = character(), sample = list(), sep = ","))

  sep <- if (identical(delim_chr, "")) {
    cand <- c(",", "\t", ";", "|", " ")
    counts <- vapply(cand, function(s)
      lengths(regmatches(raw[1], gregexpr(s, raw[1], fixed = TRUE))), integer(1))
    hit <- which(counts > 0)
    if (length(hit)) cand[hit[which.max(counts[hit])]] else ","
  } else if (identical(delim_chr, "\\t")) "\t" else delim_chr

  unq <- function(v) gsub(paste0("^", quote, "|", quote, "$"), "", v)
  h1 <- unq(strsplit(raw[1], sep, fixed = TRUE)[[1]])
  if (isTRUE(header)) { nms <- h1; body <- raw[-1] }
  else { nms <- paste0("V", seq_along(h1)); body <- raw }

  cells <- lapply(body, function(l) unq(strsplit(l, sep, fixed = TRUE)[[1]]))
  ncol <- length(nms)
  sample <- lapply(seq_len(ncol), function(j)
    vapply(cells, function(r) if (length(r) >= j) r[[j]] else NA_character_, character(1)))
  list(names = nms, sample = sample, sep = sep)
}
