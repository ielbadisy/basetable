`%||%` <- function(x, y) if (is.null(x)) y else x

#' Column names
#'
#' @param data A data.frame. Any other object (a matrix, say) goes to
#'   [base::colnames()].
#' @param ... Arguments of [base::colnames()] only.
#'
#' @return A character vector of column names.
#' @export
colnames <- function(data, ...) {
  if (!is.data.frame(data)) return(base::colnames(data, ...))
  names(bt_as_data_frame(data))
}

#' Row names
#'
#' @param data A data.frame. Any other object (a matrix, say) goes to
#'   [base::rownames()].
#' @param ... Arguments of [base::rownames()] only.
#'
#' @return A character vector of row names.
#' @export
rownames <- function(data, ...) {
  if (!is.data.frame(data)) return(base::rownames(data, ...))
  base::rownames(bt_as_data_frame(data))
}

#' Column classes
#'
#' @param data A data.frame.
#'
#' @return A basetable with one row per column giving its class.
#' @export
classes <- function(data) {
  df <- bt_as_data_frame(data)
  bt_as_data_table(data.frame(column = names(df), class = vapply(df, bt_mode, character(1)), stringsAsFactors = FALSE))
}

#' Count of distinct values per column
#'
#' @param data A data.frame.
#'
#' @return A named integer vector of distinct non-missing value counts (`NA`
#'   is not counted as a value).
#' @export
uniques <- function(data) {
  df <- bt_as_data_frame(data)
  stats::setNames(vapply(df, \(x) bt_distinct_n(x[!is.na(x)]), integer(1)), names(df))
}

#' Distinct-value count (or proportion) per column
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param prop Return the proportion of distinct values instead of the count.
#'
#' @return A named numeric vector of distinct non-missing value counts (`NA` is
#'   not counted as a value, as in [uniques()]); with `prop = TRUE`, that count
#'   divided by the number of rows.
#' @export
cardinality <- function(data, cols, prop = FALSE) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  out <- vapply(cols, function(nm) {
    x <- df[[nm]]
    n <- bt_distinct_n(x[!is.na(x)])
    if (prop) n / nrow(df) else n
  }, numeric(1))
  stats::setNames(out, cols)
}

#' Columns with a single distinct non-missing value
#'
#' @param data A data.frame.
#'
#' @return A character vector of constant column names.
#' @export
constants <- function(data) {
  df <- bt_as_data_frame(data)
  keep <- vapply(df, function(x) length(unique(stats::na.omit(x))) == 1L, logical(1))
  names(df)[keep]
}

#' Columns that are entirely blank or missing
#'
#' @param data A data.frame.
#'
#' @return A character vector of column names.
#' @export
emptycols <- function(data) {
  df <- bt_as_data_frame(data)
  names(df)[vapply(df, function(x) all(bt_is_blank(x)), logical(1)) | vapply(df, function(x) all(is.na(x)), logical(1))]
}

#' Rows that are entirely blank or missing
#'
#' @param data A data.frame.
#'
#' @return A data.frame of the fully blank rows.
#' @export
emptyrows <- function(data) {
  df <- bt_as_data_frame(data)
  mask <- do.call(cbind, lapply(df, bt_is_blank))
  keep <- rowSums(mask) == ncol(df)
  df[keep, , drop = FALSE]
}

#' Rows involved in a duplicate
#'
#' @param data A data.frame.
#'
#' @return A data.frame of the duplicated rows.
#' @export
duplicaterows <- function(data) {
  df <- bt_as_data_frame(data)
  mask <- bt_engine_duplicated(df) | bt_engine_duplicated(df, from_last = TRUE)
  bt_engine_subset(df, rows = mask)
}

#' Unique rows, in memory or straight off a delimited file
#'
#' Return unique rows, optionally considering only selected columns. With a
#' single file path as `data`, it is a fused one-pass scan that returns the
#' distinct combinations of `cols` without ever materialising the file as R
#' vectors (see [aggregate()]'s file mode).
#'
#' @param data A data.frame, or a single path to a delimited text file.
#' @param cols Optional character vector of columns used to determine
#'   uniqueness. Required when `data` is a file path.
#' @param .keep_all Keep all columns when `cols` is supplied.
#' @param ... For the file form, passed to the file reader (`where`, `delim`,
#'   `n_threads`, ...).
#'
#' @return A basetable of the unique rows.
#' @export
uniquerows <- function(data, cols = NULL, .keep_all = FALSE, ...) {
  if (is.character(data) && length(data) == 1L) {
    if (is.null(cols)) {
      stop("`uniquerows()` on a file needs `cols`.", call. = FALSE)
    }
    return(distinct_from_file(data, cols = cols, ...))
  }
  bt_engine_unique(data, by = cols, keep_all = .keep_all || is.null(cols))
}

#' Duplicated key combinations (deprecated)
#'
#' Deprecated: use [duplicatedkeys()].
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return See [duplicatedkeys()].
#' @keywords internal
#' @export
duplicatekeys <- function(data, by) {
  softdeprecated("duplicatedkeys", parent.frame())
  duplicatedkeys(data, by)
}

#' Duplicated column names
#'
#' @param data A data.frame.
#'
#' @return A character vector of the duplicated names.
#' @export
duplicatenames <- function(data) {
  df <- bt_as_data_frame(data)
  names(df)[duplicated(names(df))]
}

#' Clean column names to a unique, syntactic form
#'
#' @param data A data.frame.
#'
#' @return `data` with cleaned column names.
#' @export
cleannames <- function(data) {
  df <- bt_as_data_frame(data)
  names(df) <- bt_clean_names(names(df), method = "unique")
  bt_as_data_table(df)
}

#' Repair column names
#'
#' @param data A data.frame.
#' @param method Cleaning strategy to apply to names: `"universal"` (the default) makes names
#'   syntactic and unique as [cleannames()] does (lower case, `_` separators); `"unique"` only
#'   fills empty names with `x` and suffixes repeats (`_1`, `_2`), leaving the rest as is;
#'   `"minimal"` leaves the names unchanged.
#'
#' @return `data` with repaired column names.
#' @examples
#' d <- data.frame(1, 2, 3)
#' names(d) <- c("Subject ID", "Subject ID", "")
#' names(repairnames(d))
#' names(repairnames(d, "unique"))
#' @export
repairnames <- function(data, method = c("universal", "unique", "minimal")) {
  df <- bt_as_data_frame(data)
  nms <- names(df)
  names(df) <- switch(match.arg(method),
    universal = bt_clean_names(nms, "universal"),
    unique = { nms[is.na(nms) | !nzchar(nms)] <- "x"; make.unique(nms, sep = "_") },
    minimal = nms)
  bt_as_data_table(df)
}

#' Rename columns with a function
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param fun Function applied to each element, column, or group.
#'
#' @return `data` with the selected columns renamed.
#' @export
renamewith <- function(data, cols, fun) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  names(df)[match(cols, names(df))] <- vapply(cols, function(x) fun(x), character(1))
  bt_as_data_table(df)
}

#' Rename columns
#'
#' Rename columns using `new = old` pairs. Old column names may be supplied
#' as bare names or character strings. An unnamed argument may be a named
#' character vector `c(new = "old")`.
#'
#' @param data A data.frame.
#' @param ... Named rename expressions, as `new = old`, or named character
#'   vectors `c(new = "old")`.
#'
#' @return `data` with the named columns renamed.
#' @export
renamecols <- function(data, ...) {
  dt <- bt_as_data_table(data)
  dots <- as.list(substitute(list(...)))[-1L]

  if (length(dots) == 0L) {
    return(dt)
  }

  env <- parent.frame()
  nms <- names(dots) %||% character(length(dots))
  pairs <- lapply(seq_along(dots), \(i) {
    if (nzchar(nms[[i]])) return(stats::setNames(bt_renamecols_old_name(dots[[i]], env), nms[[i]]))
    v <- eval(dots[[i]], env)
    if (!is.character(v) || is.null(names(v)) || any(!nzchar(names(v)))) {
      stop("All rename expressions must be named as `new = old`.", call. = FALSE)
    }
    v
  })
  old_names <- unlist(pairs)
  new_names <- names(old_names)
  old_names <- bt_resolve_cols(dt, old_names)
  names(dt)[match(old_names, names(dt))] <- new_names
  dt
}

#' Move columns before or after another column
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param before Column identifying where to insert `cols` before.
#' @param after Column identifying where to insert `cols` after.
#'
#' @return `data` with columns reordered.
#' @export
move <- function(data, cols, before = NULL, after = NULL) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  remaining <- setdiff(names(df), cols)
  if (!is.null(before) && !is.null(after)) {
    stop("Use only one of `before` or `after`.", call. = FALSE)
  }
  if (is.null(before) && is.null(after)) {
    order <- c(cols, remaining)
  } else if (!is.null(before)) {
    if (is.numeric(before)) {
      pos <- before
    } else {
      before <- bt_resolve_cols(df, before)
      if (length(before) != 1L) stop("`before` must identify one column.", call. = FALSE)
      pos <- match(before, remaining)
    }
    order <- append(remaining, cols, after = pos - 1L)
  } else {
    if (is.numeric(after)) {
      pos <- after
    } else {
      after <- bt_resolve_cols(df, after)
      if (length(after) != 1L) stop("`after` must identify one column.", call. = FALSE)
      pos <- match(after, remaining)
    }
    order <- append(remaining, cols, after = pos)
  }
  bt_as_data_table(df[, order, drop = FALSE])
}

#' Move columns to the front
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#'
#' @return `data` with `cols` moved first.
#' @export
firstcols <- function(data, cols) move(data, cols, before = 1L)

#' Move columns to the back
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#'
#' @return `data` with `cols` moved last.
#' @export
lastcols <- function(data, cols) move(data, cols, after = ncol(bt_as_data_frame(data)) - length(bt_resolve_cols(bt_as_data_frame(data), cols)))

#' First `n` rows
#'
#' @param data A data.frame.
#' @param n Integer count.
#'
#' @return The first `n` rows of `data`.
#' @export
firstrows <- function(data, n = 1L) {
  df <- bt_as_data_frame(data)
  n <- max(0L, min(as.integer(n), nrow(df)))
  rows <- if (n == 0L) integer() else seq_len(n)
  bt_engine_subset(df, rows = rows)
}

#' Last `n` rows
#'
#' @param data A data.frame.
#' @param n Integer count.
#'
#' @return The last `n` rows of `data`.
#' @export
lastrows <- function(data, n = 1L) {
  df <- bt_as_data_frame(data)
  n <- max(0L, min(as.integer(n), nrow(df)))
  rows <- if (n == 0L) integer() else seq.int(nrow(df) - n + 1L, nrow(df))
  bt_engine_subset(df, rows = rows)
}

#' Sample `n` rows without replacement
#'
#' @param data A data.frame.
#' @param n Integer count.
#' @param by Optional character vector of grouping columns; sample `n` rows
#'   within each group.
#'
#' @details When `n` exceeds the number of rows (or a group size, with `by`),
#'   all those rows are taken and a warning says so. Sampled rows are always
#'   returned in their original order.
#'
#' @return A random sample of `n` rows.
#' @export
samplerows <- function(data, n, by = NULL) {
  df <- bt_as_data_frame(data)
  n <- as.integer(n)
  grows <- if (is.null(by)) list(seq_len(nrow(df))) else
    bt_group_rows(bt_engine_groups(df, bt_resolve_cols(df, by))$id)
  if (any(lengths(grows) < n)) {
    warning("`n` exceeds the number of rows", if (!is.null(by)) " in some groups",
            "; taking all of them.", call. = FALSE)
  }
  idx <- sort(unlist(lapply(grows, \(g) g[sample.int(length(g), min(n, length(g)))]),
                     use.names = FALSE))
  bt_as_data_table(df[idx, , drop = FALSE])
}

#' Sample a fraction of rows without replacement
#'
#' @param data A data.frame.
#' @param frac Fraction of rows to sample.
#' @param by Optional character vector of grouping columns; sample `frac` of
#'   each group (rounded up). Sampled rows are returned in their original
#'   order.
#'
#' @return A random sample of rows.
#' @export
samplefrac <- function(data, frac, by = NULL) {
  df <- bt_as_data_frame(data)
  if (is.null(by)) {
    return(bt_as_data_table(df[sample.int(nrow(df), ceiling(nrow(df) * frac)), , drop = FALSE]))
  }
  by <- bt_resolve_cols(df, by)
  grows <- bt_group_rows(bt_engine_groups(df, by)$id)
  idx <- sort(unlist(lapply(grows, function(g) {
    g[sample.int(length(g), min(length(g), ceiling(length(g) * frac)))]
  }), use.names = FALSE))
  bt_as_data_table(df[idx, , drop = FALSE])
}

#' Order rows by one or more columns
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#' @param decreasing Sort in decreasing order.
#' @param na.last Placement of missing values when sorting.
#'
#' @return `data` sorted by `by`.
#' @export
orderrows <- function(data, by, decreasing = FALSE, na.last = TRUE) {
  bt_engine_order(data, by = by, decreasing = decreasing, na.last = na.last)
}

#' Reverse row order, or reverse strings
#'
#' @param data A data.frame, or a character vector.
#'
#' @return For a data.frame, `data` with rows in reverse order. For a
#'   character vector, each string reversed character by character (`NA` stays
#'   `NA`); previously a character vector was turned into a one-column
#'   basetable with its rows reversed.
#' @examples
#' reverse(c("abc", "de"))
#' @export
reverse <- function(data) {
  if (is.character(data)) {
    return(vapply(enc2utf8(data), \(s) if (is.na(s)) NA_character_ else intToUtf8(rev(utf8ToInt(s))),
                  character(1), USE.NAMES = FALSE))
  }
  df <- bt_as_data_frame(data)
  rows <- if (nrow(df) == 0L) integer() else rev(seq_len(nrow(df)))
  bt_engine_subset(df, rows = rows)
}

#' First row within each group
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#' @param order Optional column(s) used to break ties before picking first/last rows.
#' @param na.last Where rows with a missing `order` value sort. The default
#'   `TRUE` puts them last, so the earliest non-missing `order` value is picked.
#'
#' @return One row per group.
#' @export
firstby <- function(data, by, order = NULL, na.last = TRUE) {
  df <- bt_as_data_frame(data)
  if (!is.null(order)) df <- bt_order_data(df, order, na.last = na.last)
  df <- df[!duplicated(df[, bt_resolve_cols(df, by), drop = FALSE]), , drop = FALSE]
  bt_as_data_table(df)
}

#' Last row within each group
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#' @param order Optional column(s) used to break ties before picking first/last rows.
#' @param na.last Where rows with a missing `order` value sort. The default
#'   `FALSE` puts them first (as missing values sort lowest in SAS), so the
#'   latest non-missing `order` value is picked, as SAS `LAST.` does.
#'
#' @return One row per group.
#' @export
lastby <- function(data, by, order = NULL, na.last = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(order)) df <- bt_order_data(df, order, na.last = na.last)
  key <- bt_resolve_cols(df, by)
  keep <- !duplicated(df[, key, drop = FALSE], fromLast = TRUE)
  bt_as_data_table(df[keep, , drop = FALSE])
}

#' Remove duplicate rows, optionally by key
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#' @param keep Which duplicate to keep.
#'
#' @return `data` with duplicates removed.
#' @export
removeduplicates <- function(data, by = NULL, keep = c("first", "last", "none")) {
  keep <- match.arg(keep)
  df <- bt_as_data_frame(data)
  if (keep == "first") {
    return(bt_engine_subset(df, rows = !bt_engine_duplicated(df, by = by)))
  }
  if (keep == "last") {
    return(bt_engine_subset(df, rows = !bt_engine_duplicated(df, by = by, from_last = TRUE)))
  }
  mask <- !bt_engine_duplicated(df, by = by) & !bt_engine_duplicated(df, by = by, from_last = TRUE)
  bt_engine_subset(df, rows = mask)
}

#' Row-wise minimum across columns
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of row minimums.
#' @export
rowmin <- function(data, cols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  do.call(pmin, c(as.list(df), na.rm = na.rm))
}

#' Row-wise maximum across columns
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of row maximums.
#' @export
rowmax <- function(data, cols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  do.call(pmax, c(as.list(df), na.rm = na.rm))
}

#' Row-wise `any()` across columns
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A logical vector.
#' @export
rowany <- function(data, cols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  mat <- as.matrix(df)
  if (na.rm) {
    mat[is.na(mat)] <- FALSE
    return(rowSums(mat) > 0)
  }
  has_na <- rowSums(is.na(mat)) > 0
  mat[is.na(mat)] <- FALSE
  out <- rowSums(mat) > 0
  out[has_na & !out] <- NA
  out
}

#' Row-wise `all()` across columns
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A logical vector.
#' @export
rowall <- function(data, cols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  mat <- as.matrix(df)
  if (na.rm) {
    mat[is.na(mat)] <- TRUE
    return(rowSums(!mat) == 0)
  }
  has_na <- rowSums(is.na(mat)) > 0
  mat[is.na(mat)] <- TRUE
  out <- rowSums(!mat) == 0
  out[has_na & out] <- NA
  out
}

#' Count matches of a value across columns, per row
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param value Value to test, assign, or match against.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return An integer vector.
#' @export
rowcount <- function(data, cols = NULL, value = TRUE, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  eqmat <- sapply(df, function(x) x == value)
  if (is.null(dim(eqmat))) eqmat <- matrix(eqmat, nrow = nrow(df))
  as.integer(rowSums(eqmat, na.rm = na.rm))
}

#' First non-missing value across columns, per row
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A vector of first values. When all columns share one class (Date,
#'   POSIXct, numeric, ...) the result keeps it; otherwise it is the common
#'   type of [as.matrix()].
#' @export
rowfirst <- function(data, cols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  if (bt_same_class(df)) return(bt_row_pick(df, na.rm))
  mat <- as.matrix(df)
  if (!na.rm) return(mat[, 1L])
  nonna <- !is.na(mat)
  idx <- max.col(nonna, ties.method = "first")
  out <- mat[cbind(seq_len(nrow(mat)), idx)]
  out[rowSums(nonna) == 0] <- NA
  out
}

#' Last non-missing value across columns, per row
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A vector of last values, with the same class rule as [rowfirst()].
#' @export
rowlast <- function(data, cols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  if (bt_same_class(df)) return(bt_row_pick(rev(df), na.rm))
  mat <- as.matrix(df)
  if (!na.rm) return(mat[, ncol(mat)])
  nonna <- !is.na(mat)
  idx_rev <- max.col(nonna[, rev(seq_len(ncol(nonna))), drop = FALSE], ties.method = "first")
  idx <- ncol(mat) - idx_rev + 1L
  out <- mat[cbind(seq_len(nrow(mat)), idx)]
  out[rowSums(nonna) == 0] <- NA
  out
}

# Factors are left to the matrix path: their levels may differ across columns.
bt_same_class <- function(df) {
  ncol(df) > 0L && !any(vapply(df, is.factor, logical(1))) &&
    length(unique(lapply(df, class))) == 1L
}

bt_row_pick <- function(df, na.rm) {
  out <- df[[1L]]
  if (na.rm) for (v in df[-1L]) { i <- is.na(out); out[i] <- v[i] }
  out
}

#' Apply a function row-wise
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param fun Function applied to each element, column, or group.
#' @param ... Additional arguments (unused, or passed through depending on the function).
#'
#' @return The result of `fun` applied to each row.
#' @export
rowapply <- function(data, cols = NULL, fun, ...) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  apply(df, 1L, fun, ...)
}

#' Lag a vector
#'
#' @param x An atomic vector.
#' @param n Integer count.
#' @param default Value used to fill positions with no lagged observation.
#'
#' @return `x` shifted forward by `n` positions, with the length and class of `x`.
#' @export
lagvalue <- function(x, n = 1L, default = NA) {
  i <- seq_along(x) - n
  out <- x[replace(i, i < 1L, NA)]
  out[i < 1L] <- default
  out
}

#' Lead a vector
#'
#' @param x An atomic vector.
#' @param n Integer count.
#' @param default Value used to fill positions with no leading observation.
#'
#' @return `x` shifted backward by `n` positions, with the length and class of `x`.
#' @export
leadvalue <- function(x, n = 1L, default = NA) {
  i <- seq_along(x) + n
  out <- x[replace(i, i > length(x), NA)]
  out[i > length(x)] <- default
  out
}

#' Lagged difference, or row difference of two tables
#'
#' With a vector, the lagged difference `x[i] - x[i - lag]`, padded with `NA`.
#' With a data frame, the rows of `x` absent from a second table: then the
#' second argument is that table and the call is [diffrows()].
#'
#' @param x An atomic vector, or a data frame.
#' @param lag Lag used for the difference; a data frame `y` when `x` is one.
#' @param by With data frames, key columns passed to [diffrows()].
#'
#' @return A numeric vector of differences, or a basetable of rows.
#' @examples
#' difference(c(1, 3, 6))
#' difference(data.frame(id = 1:3), data.frame(id = 2))
#' @export
difference <- function(x, lag = 1L, by = NULL) {
  if (is.data.frame(x)) return(diffrows(x, lag, by = by))
  c(rep(NA, lag), diff(x, lag = lag))
}

#' Row position
#'
#' @param x An atomic vector.
#'
#' @return An integer sequence along `x`.
#' @export
rownumber <- function(x) seq_along(x)

#' Dense rank of a vector
#'
#' @param x An atomic vector.
#'
#' @return An integer vector of dense ranks.
#' @export
denserank <- function(x) match(x, sort(unique(x)))

#' Percentile rank of a vector
#'
#' Computes `(rank - 1) / (n - 1)`, where `rank` is the minimum rank of tied
#' values and `n` the number of non-missing values, as SQL `PERCENT_RANK()`
#' and `dplyr::percent_rank()`: the smallest value gets 0, the largest 1.
#'
#' @param x An atomic vector.
#'
#' @return A numeric vector of percentile ranks in `[0, 1]`; missing values stay missing.
#' @export
percentrank <- function(x) (rank(x, ties.method = "min", na.last = "keep") - 1) / (sum(!is.na(x)) - 1)

#' Cumulative empirical distribution
#'
#' The proportion of non-missing values less than or equal to each value
#' (the empirical CDF evaluated at `x`), as SQL `CUME_DIST()` and
#' `dplyr::cume_dist()`.
#'
#' @param x An atomic vector.
#'
#' @return A numeric vector in `(0, 1]`; missing values stay missing.
#' @examples
#' cumedist(c(1, 2, 2, 3))
#' @export
cumedist <- function(x) rank(x, ties.method = "max", na.last = "keep") / sum(!is.na(x))

#' Cumulative mean
#'
#' @param x An atomic vector.
#' @param na.rm If `TRUE`, missing values are skipped: each position gets the
#'   mean of the non-missing values up to it (`NA` before the first one). If
#'   `FALSE` (default), a missing value makes every later mean missing.
#'
#' @return A numeric vector.
#' @examples
#' cumavg(c(1, NA, 3), na.rm = TRUE)
#' @export
cumavg <- function(x, na.rm = FALSE) {
  if (!na.rm) return(cumsum(x) / seq_along(x))
  k <- cumsum(!is.na(x))
  out <- cumsum(replace(x, is.na(x), 0)) / k
  out[k == 0L] <- NA
  out
}

#' Cumulative row counter
#'
#' Soft-deprecated: use [rownumber()], which returns the same sequence.
#'
#' @param x An atomic vector.
#'
#' @return An integer sequence along `x`.
#' @keywords internal
#' @export
cumcount <- function(x) {
  softdeprecated("rownumber", parent.frame())
  rownumber(x)
}

bt_roll_window <- function(n, width, align) {
  switch(
    align,
    right = lapply(seq_len(n), function(i) seq.int(max(1L, i - width + 1L), i)),
    left = lapply(seq_len(n), function(i) seq.int(i, min(n, i + width - 1L))),
    center = {
      left <- floor((width - 1L) / 2L)
      right <- width - left - 1L
      lapply(seq_len(n), function(i) seq.int(max(1L, i - left), min(n, i + right)))
    }
  )
}

bt_roll_apply <- function(x, width, FUN, align = c("right", "left", "center"), fill = NA, partial = TRUE, ...) {
  align <- match.arg(align)
  idxs <- bt_roll_window(length(x), width, align)
  out <- vapply(idxs, function(idx) {
    if (length(idx) == 0L || (!partial && length(idx) < width)) return(fill)
    FUN(x[idx], ...)
  }, FUN.VALUE = FUN(x[seq_len(min(width, length(x)))], ...))
  out
}

#' Rolling mean
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling means.
#' @export
rollmean <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, mean, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling sum
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling sums.
#' @export
rollsum <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, sum, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling minimum
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling minimums.
#' @export
rollmin <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, min, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling maximum
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling maximums.
#' @export
rollmax <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, max, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling median
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling medians.
#' @export
rollmedian <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, stats::median, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling standard deviation
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling standard deviations.
#' @export
rollsd <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, stats::sd, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling variance
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling variances.
#' @export
rollvar <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, stats::var, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling product
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A numeric vector of rolling products.
#' @export
rollprod <- function(x, width, align = c("right", "left", "center"), fill = NA, partial = FALSE, na.rm = FALSE) {
  bt_roll_apply(x, width, prod, align = align, fill = fill, partial = partial, na.rm = na.rm)
}

#' Rolling window apply
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param FUN Function applied to each rolling window.
#' @param ... Additional arguments (unused, or passed through depending on the function).
#' @param align Alignment of the rolling window relative to each position.
#' @param fill Value used for positions where no window/result is available.
#' @param partial Allow partial windows at the boundaries.
#'
#' @return A vector with one result per window.
#' @export
rollapply <- function(x, width, FUN, ..., align = c("right", "left", "center"), fill = NA, partial = FALSE) {
  bt_roll_apply(x, width, FUN, align = align, fill = fill, partial = partial, ...)
}

#' Apply a function to selected columns
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param fun Function applied to each element, column, or group.
#' @param ... Additional arguments (unused, or passed through depending on the function).
#'
#' @return `data` with the selected columns transformed.
#' @export
applycols <- function(data, cols, fun, ...) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  for (nm in cols) df[[nm]] <- fun(df[[nm]], ...)
  bt_as_data_table(df)
}

#' Replace selected columns with new values
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param values Vector or list of replacement values, or a function applied
#'   to each selected column.
#'
#' @return `data` with the selected columns replaced.
#' @export
replacecols <- function(data, cols, values) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  if (is.function(values)) values <- lapply(df[cols], values)
  if (length(values) == 1L && is.list(values[[1L]]) && !is.data.frame(values[[1L]])) values <- values[[1L]]
  if (length(values) != length(cols)) stop("`values` must match `cols`.", call. = FALSE)
  for (i in seq_along(cols)) df[[cols[[i]]]] <- values[[i]]
  bt_as_data_table(df)
}

#' Replace values in selected columns where a condition holds
#'
#' @param data A data.frame.
#' @param condition A logical expression evaluated in the context of `data`.
#' @param cols Character vector of column names.
#' @param value Value to test, assign, or match against.
#'
#' @return `data` with matching values replaced.
#' @export
replacewhere <- function(data, condition, cols, value) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  cond <- bt_eval_logical(substitute(condition), df, nrow(df))
  for (nm in cols) {
    vec <- df[[nm]]
    vec[cond] <- value
    df[[nm]] <- vec
  }
  bt_as_data_table(df)
}

#' Grouped counts with proportions
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#' @param margin Column(s) defining the totals used to compute proportions.
#' @param na.rm If `TRUE`, rows with a missing value in `by` are dropped
#'   before counting, so they are not in the proportion denominators. If
#'   `FALSE` (default) they are counted, and their rows come last.
#'
#' @return A basetable of counts (and proportions when `margin` is supplied).
#' @export
propcount <- function(data, by, margin = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  by <- bt_resolve_cols(df, by)
  if (na.rm) df <- df[stats::complete.cases(df[by]), , drop = FALSE]
  out <- count(df, by = by, sort = FALSE, name = "n")
  out <- bt_na_last(out, by)
  if (is.null(margin)) {
    out$prop <- out$n / sum(out$n)
    return(out)
  }
  margin <- bt_resolve_cols(out, margin)
  group_rows <- bt_group_rows(bt_engine_groups(out, margin)$id)
  out$prop <- NA_real_
  for (idx in group_rows) out$prop[idx] <- out$n[idx] / sum(out$n[idx])
  bt_as_data_table(out)
}

#' Apply a function to each group
#'
#' @param data A data.frame.
#' @param by Character vector of column names identifying groups or join keys.
#' @param fun Function applied to each element, column, or group.
#' @param ... Additional arguments (unused, or passed through depending on the function).
#' @param bind Combine the per-group results into a single table.
#' @param id Optional name for a source identifier column.
#'
#' @return A list of per-group results, or a combined table when `bind = TRUE`.
#' @export
applyby <- function(data, by, fun, ..., bind = FALSE, id = ".group") {
  pieces <- bt_split_by(data, by = by, keepby = TRUE)
  out <- lapply(pieces, function(piece) fun(piece, ...))
  if (!bind) return(out)
  bt_rbind_fill(out, fill = TRUE, id = id)
}

#' Rows of `x` whose key is absent from `y`
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#' @param by.x,by.y Key columns of `x` and `y` when their names differ, as in
#'   [merge()]; both default to `by`.
#'
#' @return Rows of `x` whose key is not present in `y`.
#' @examples
#' a <- data.frame(id = 1:3); b <- data.frame(key = 2:4)
#' unmatchedkeys(a, b, by.x = "id", by.y = "key")
#' @export
unmatchedkeys <- function(x, y, by, by.x = by, by.y = by) {
  k <- bt_keys_xy(x, y, by.x, by.y)
  antimerge(k$x, k$y, by = k$by)
}

# x and y keyed on by.x: y reduced to its by.y columns, renamed to by.x
bt_keys_xy <- function(x, y, by.x, by.y) {
  x <- bt_as_data_frame(x)
  y <- bt_as_data_frame(y)
  by.x <- bt_resolve_cols(x, by.x)
  y <- y[bt_resolve_cols(y, by.y)]
  if (length(by.x) != length(y)) stop("`by.x` and `by.y` must have the same length.", call. = FALSE)
  names(y) <- by.x
  list(x = x, y = y, by = by.x)
}

#' Rows of `x` whose key is present in `y`
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#' @param by.x,by.y Key columns of `x` and `y` when their names differ, as in
#'   [merge()]; both default to `by`.
#'
#' @return Rows of `x` whose key is present in `y`.
#' @export
matchedkeys <- function(x, y, by, by.x = by, by.y = by) {
  k <- bt_keys_xy(x, y, by.x, by.y)
  semimerge(k$x, k$y, by = k$by)
}

#' Cardinality of a join key relationship
#'
#' Uniqueness is checked across all rows of each input, including unmatched
#' keys. Repeated missing keys are treated as duplicates. This describes the
#' inputs, rather than only the keys that would match in a join.
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#' @param by.x,by.y Key columns of `x` and `y` when their names differ, as in
#'   [merge()]; both default to `by`.
#'
#' @return One of `"one-to-one"`, `"one-to-many"`, `"many-to-one"`, `"many-to-many"`.
#' @export
joinrelationship <- function(x, y, by, by.x = by, by.y = by) {
  k <- bt_keys_xy(x, y, by.x, by.y)
  x_dup <- any(duplicated(k$x[k$by]))
  y_dup <- any(duplicated(k$y))
  if (!x_dup && !y_dup) "one-to-one" else if (!x_dup && y_dup) "one-to-many" else if (x_dup && !y_dup) "many-to-one" else "many-to-many"
}

#' Join to the nearest key value
#'
#' Join each row of `x` to the row of `y` whose last key is closest, the
#' other keys matching exactly: [rollingmerge()] with `direction = "nearest"`.
#'
#' @param x,y Data frames or basetables to join.
#' @param by Character vector of join columns; the last is matched to its
#'   nearest value.
#' @param tolerance Maximum distance allowed for a match.
#'
#' @return See [rollingmerge()]; the matched `y` key comes back suffixed
#'   (e.g. `t.y`).
#' @export
nearestmerge <- function(x, y, by, tolerance = Inf) {
  rollingmerge(x, y, by = by, direction = "nearest", tolerance = tolerance)
}

#' Row-bind tables, filling missing columns
#'
#' Combine data frames by row, filling columns that are
#' missing from some inputs with `NA`.
#'
#' @param ... Data frames to combine, or a single list of them.
#' @param id Optional name for a source identifier column recording which
#'   input each row came from.
#' @param fill Fill missing columns with `NA` instead of erroring when inputs
#'   have different columns.
#' @param typeconflict How to handle a column whose type differs across
#'   inputs. `"error"` (the default) stops with a message naming the column
#'   and the conflicting types before any coercion happens. `"coerce"` skips
#'   the check and allows ordinary vector coercion while binding.
#'
#' @return A combined basetable.
#' @export
rbindfill <- function(..., id = NULL, fill = TRUE, typeconflict = c("error", "coerce")) {
  typeconflict <- match.arg(typeconflict)
  dots <- list(...)
  if (length(dots) == 1L && is.list(dots[[1L]]) && !inherits(dots[[1L]], "data.frame")) dots <- dots[[1L]]
  dfs <- lapply(dots, bt_as_data_frame)
  if (typeconflict == "error") bt_assert_no_type_conflicts(dfs)
  bt_rbind_fill(dfs, fill = fill, id = id)
}

#' Set union of rows
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return The union of `x` and `y`.
#' @export
unionrows <- function(x, y, by = NULL) {
  df <- rbindfill(x, y)
  if (!is.null(by)) df <- uniquerows(df, cols = by, .keep_all = TRUE)
  bt_as_data_table(unique(bt_as_data_frame(df)))
}

#' Set intersection of rows
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return Rows of `x` also present in `y`. With `by = NULL`, rows are
#'   compared on every column of `x`, all of which must exist in `y`.
#' @export
intersectrows <- function(x, y, by = NULL) {
  by <- by %||% bt_all_row_cols(x, y)
  bt_as_data_table(matchedkeys(x, y, by))
}

#' Set difference of rows
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return Rows of `x` absent from `y`. With `by = NULL`, rows are compared
#'   on every column of `x`, all of which must exist in `y`.
#' @export
diffrows <- function(x, y, by = NULL) {
  by <- by %||% bt_all_row_cols(x, y)
  bt_as_data_table(unmatchedkeys(x, y, by))
}

# Whole-row key for the set verbs: every column of `x`, required in `y`.
bt_all_row_cols <- function(x, y) {
  cols <- names(x)
  missing <- setdiff(cols, names(y))
  if (length(missing)) {
    stop("`y` is missing column(s) of `x`: ", paste(missing, collapse = ", "),
         "; supply `by`.", call. = FALSE)
  }
  cols
}

#' Compare two tables' rows for equality
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @details With `by = NULL`, the comparison is [identical()] on the two tables
#'   as data frames: row order, column order, types and attributes must all
#'   agree. Supply `by` to compare the rows as sets: both tables are ordered
#'   on `by` (then the other columns) and compared with [all.equal()]
#'   ignoring attributes, so row order and row names do not matter.
#' @return A single logical value.
#' @examples
#' a <- data.frame(id = 1:2, v = c("x", "y"))
#' equalrows(a, a[2:1, ])            # FALSE: row order differs
#' equalrows(a, a[2:1, ], by = "id") # TRUE
#' @export
equalrows <- function(x, y, by = NULL) {
  x_df <- bt_as_data_frame(x); y_df <- bt_as_data_frame(y)
  if (is.null(by)) return(identical(x_df, y_df))
  by <- bt_resolve_cols(x_df, by); bt_resolve_cols(y_df, by)
  x_dt <- x_df[c(by, setdiff(names(x_df), by))]
  y_dt <- y_df[c(by, setdiff(names(y_df), by))]
  x_dt <- bt_engine_order(x_dt, by = names(x_dt))
  y_dt <- bt_engine_order(y_dt, by = names(y_dt))
  isTRUE(all.equal(x_dt, y_dt, check.attributes = FALSE))
}

#' Reshape columns into key/value rows
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param names Name for the resulting key/value column, depending on the function.
#' @param values Vector or list of replacement values.
#' @param idcols Columns to keep as row identifiers.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return A long-format basetable.
#' @export
tolong <- function(data, cols, names = "variable", values = "value", idcols = NULL, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  idcols <- if (is.null(idcols)) setdiff(names(df), cols) else bt_resolve_cols(df, idcols)
  rows <- list()
  for (col in cols) {
    piece <- df[idcols]
    piece[[names]] <- col
    piece[[values]] <- df[[col]]
    if (na.rm) piece <- piece[!is.na(piece[[values]]), , drop = FALSE]
    rows[[length(rows) + 1L]] <- piece
  }
  bt_rbind_fill(rows)
}

#' Reshape rows into columns
#'
#' @param data A data.frame.
#' @param names Column whose values become the new column names.
#' @param values Column whose values fill the new columns.
#' @param idcols Columns to keep as row identifiers. Defaults to every column
#'   other than `names` and `values`.
#' @param fun Function that reduces the values falling in one cell. When
#'   `NULL` (the default), each cell takes its single value; if any cell holds
#'   more than one value, cells are counted with `length()` and a message says
#'   so.
#' @param fill Value used for cells with no matching row.
#'
#' @return A wide-format basetable.
#' @export
towide <- function(data, names, values, idcols = NULL, fun = NULL, fill = NA) {
  df <- bt_as_data_frame(data)
  idcols <- if (is.null(idcols)) setdiff(names(df), c(names, values)) else bt_resolve_cols(df, idcols)
  bt_resolve_cols(df, c(names, values, idcols))
  name_vec <- as.character(df[[names]])
  value_vec <- df[[values]]
  lvls <- unique(name_vec)

  if (length(idcols) > 0L) {
    groups <- bt_engine_groups(df, idcols)
    gid <- groups$id
    out <- as.list(bt_as_data_frame(bt_engine_subset(df, rows = groups$first, cols = idcols)))
    ng <- length(groups$first)
  } else {
    gid <- rep(1L, nrow(df))
    out <- list()
    ng <- 1L
  }

  agg <- fun
  if (is.null(agg)) {
    if (anyDuplicated(data.frame(gid, name_vec))) {
      message("`towide()`: some cells hold several values; counting them with `length()`. ",
              "Supply `fun` to choose a summary.")
      agg <- length
    } else {
      # one value per cell: index the source so factor, Date and other classes survive
      nofill <- length(fill) == 1L && is.na(fill)
      if (is.factor(value_vec) && !nofill) {
        value_vec <- factor(value_vec, levels = union(levels(value_vec), as.character(fill)))
      }
      for (lvl in lvls) {
        at <- which(name_vec == lvl)
        idx <- rep(NA_integer_, ng); idx[gid[at]] <- at
        col <- value_vec[idx]
        if (!nofill) col[is.na(idx)] <- fill
        out[[as.character(lvl)]] <- col
      }
      return(bt_as_data_table(as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)))
    }
  }

  for (lvl in lvls) {
    col <- rep(fill, ng)
    at <- which(name_vec == lvl)
    if (length(at) > 0L) {
      for (g in base::split(at, gid[at])) {
        col[[gid[g[[1L]]]]] <- agg(value_vec[g])
      }
    }
    out[[as.character(lvl)]] <- col
  }

  bt_as_data_table(as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE))
}

#' Split one column into several
#'
#' @param data A data.frame.
#' @param column Name of a single column.
#' @param into Names of the columns produced by splitting.
#' @param sep Separator: a literal string, or a regular expression when
#'   `fixed = FALSE`.
#' @param remove Drop the source column(s) after the operation.
#' @param extra What to do with pieces beyond `into`: `"warn"` (drop them
#'   with a warning), `"drop"` (drop silently) or `"merge"` (keep the rest of
#'   the string, separators included, in the last column).
#' @param fill What to do when a value has fewer pieces than `into`:
#'   `"warn"` (pad with `NA` on the right, with a warning), `"right"` (pad on
#'   the right) or `"left"` (pad on the left).
#' @param fixed Treat `sep` as a literal string (default) rather than a
#'   regular expression.
#'
#' @return `data` with `column` split into `into`.
#' @export
separate <- function(data, column, into, sep, remove = TRUE, extra = c("warn", "drop", "merge"),
                     fill = c("warn", "left", "right"), fixed = TRUE) {
  df <- bt_as_data_frame(data)
  column <- bt_resolve_cols(df, column)
  extra <- match.arg(extra); fill <- match.arg(fill)
  k <- length(into)
  x <- as.character(df[[column]])
  m <- gregexpr(sep, x, fixed = fixed)
  parts <- lapply(seq_along(x), \(i) {
    if (is.na(x[[i]])) return(rep(NA_character_, k))
    at <- m[[i]]; at <- if (at[[1L]] == -1L) integer() else at
    if (extra == "merge") at <- utils::head(at, k - 1L)
    len <- attr(m[[i]], "match.length")[seq_along(at)]
    substring(x[[i]], c(1L, at + len), c(at - 1L, nchar(x[[i]])))
  })
  np <- lengths(parts)
  if (extra == "warn" && any(np > k)) {
    warning(sprintf("`separate()`: %d value(s) had more than %d pieces; extra pieces dropped.",
                    sum(np > k), k), call. = FALSE)
  }
  short <- np < k & !is.na(x)
  if (fill == "warn" && any(short)) {
    warning(sprintf("`separate()`: %d value(s) had fewer than %d pieces; padded with NA on the right.",
                    sum(short), k), call. = FALSE)
  }
  padded <- lapply(parts, \(p) {
    if (length(p) < k && fill == "left") c(rep(NA_character_, k - length(p)), p) else p[seq_len(k)]
  })
  out <- as.data.frame(matrix(unlist(padded), ncol = k, byrow = TRUE), stringsAsFactors = FALSE)
  names(out) <- into
  if (remove) df[[column]] <- NULL
  bt_as_data_table(cbind(df, out, stringsAsFactors = FALSE))
}

#' Combine several columns into one
#'
#' @param data A data.frame.
#' @param column Name of a single column.
#' @param cols Character vector of column names.
#' @param sep Separator string.
#' @param remove Drop the source column(s) after the operation.
#' @param na.rm Drop missing values before computing the result.
#'
#' @return `data` with `cols` combined into `column`.
#' @export
unite <- function(data, column, cols, sep = "_", remove = TRUE, na.rm = FALSE) {
  df <- bt_as_data_frame(data)
  cols <- bt_resolve_cols(df, cols)
  new <- if (na.rm) {
    apply(df[, cols, drop = FALSE], 1L, function(x) paste(x[!is.na(x)], collapse = sep))
  } else {
    do.call(paste, c(df[cols], list(sep = sep)))
  }
  keep <- if (remove) setdiff(names(df), cols) else names(df)
  df <- df[, keep, drop = FALSE]
  df[[column]] <- new
  bt_as_data_table(df)
}

#' Transpose a table
#'
#' @param data A data.frame.
#'
#' @return A transposed basetable. Its first column, `column`, holds the
#'   input column names; the other columns are named from the input row
#'   names (`V1`, `V2`, ... when these are the default row numbers).
#' @export
transpose <- function(data) {
  df <- bt_as_data_frame(data)
  out <- as.data.frame(t(df), stringsAsFactors = FALSE)
  if (.row_names_info(df) < 0L) names(out) <- paste0("V", seq_len(ncol(out)))
  bt_as_data_table(cbind(data.frame(column = names(df), stringsAsFactors = FALSE), out))
}

#' Recode matching values to `NA`
#'
#' @param x An atomic vector.
#' @param values Vector or list of replacement values.
#'
#' @return `x` with matches replaced by `NA`.
#' @export
naif <- function(x, values) {
  x[x %in% values] <- NA
  x
}

#' Replace `NA` with a value
#'
#' @param x An atomic vector.
#' @param value Value to test, assign, or match against.
#'
#' @return `x` with missing values replaced.
#' @export
nato <- function(x, value) {
  x[is.na(x)] <- value
  x
}

#' Recode blank strings to `NA`
#'
#' @param x An atomic vector.
#'
#' @return `x` with blanks replaced by `NA`.
#' @export
blanktona <- function(x) {
  x[bt_is_blank(x)] <- NA
  x
}

#' Replace `NA` with an empty string
#'
#' @param x An atomic vector.
#'
#' @return `x` with missing values replaced by `""`.
#' @export
natoblank <- function(x) {
  x[is.na(x)] <- ""
  x
}

#' Recode values by lookup
#'
#' @param x An atomic vector.
#' @param old Baseline data.frame ("before" state).
#' @param new Updated data.frame ("after" state), or replacement values when used for value substitution.
#'
#' @return `x` with matched values replaced.
#' @export
replacevalues <- function(x, old, new) {
  map <- stats::setNames(new, old)
  out <- x
  idx <- match(as.character(x), names(map))
  keep <- !is.na(idx)
  out[keep] <- unname(map[idx[keep]])
  out
}

#' Fill missing values both forward and backward within groups
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return `data` with `cols` filled in both directions.
#' @export
fillboth <- function(data, cols, by = NULL) {
  fillup(filldown(data, cols = cols, by = by), cols = cols, by = by)
}

#' Trim leading and trailing whitespace
#'
#' @param x An atomic vector.
#'
#' @return A trimmed character vector.
#' @export
trim <- function(x) trimws(x)
#' Trim and collapse internal whitespace
#'
#' @param x An atomic vector.
#'
#' @return A cleaned character vector.
#' @export
squish <- function(x) gsub("\\s+", " ", trimws(x))
#' Convert to lower case
#'
#' @param x An atomic vector.
#'
#' @return A lower-case character vector.
#' @export
lower <- function(x) tolower(x)
#' Convert to upper case
#'
#' @param x An atomic vector.
#'
#' @return An upper-case character vector.
#' @export
upper <- function(x) toupper(x)
#' Convert to title case
#'
#' @param x An atomic vector.
#'
#' @return A title-case character vector.
#' @export
titlecase <- function(x) tools::toTitleCase(tolower(x))
#' Convert to sentence case
#'
#' @param x An atomic vector.
#'
#' @return A sentence-case character vector.
#' @export
sentencecase <- function(x) paste0(toupper(substr(tolower(x), 1, 1)), substring(tolower(x), 2))
#' Character length
#'
#' @param x An atomic vector.
#'
#' @return An integer vector of character counts.
#' @export
textlen <- function(x) nchar(x, type = "chars", allowNA = TRUE)
#' First `n` characters
#'
#' @param x An atomic vector.
#' @param n Integer count.
#'
#' @return A character vector.
#' @export
left <- function(x, n) substr(x, 1L, n)
#' Last `n` characters
#'
#' @param x An atomic vector.
#' @param n Integer count.
#'
#' @return A character vector.
#' @export
right <- function(x, n) substr(x, pmax(1L, nchar(x) - n + 1L), nchar(x))
#' Substring between two positions
#'
#' @param x An atomic vector.
#' @param start Start bound (inclusive).
#' @param end End bound (inclusive).
#'
#' @return A character vector.
#' @export
middle <- function(x, start, end) substr(x, start, end)
#' Truncate text with an ellipsis
#'
#' @param x An atomic vector.
#' @param n Integer count.
#' @param ellipsis String appended to truncated text.
#' @param ... Passed to [base::truncate()] when `x` is a connection.
#' @details basetable's `truncate()` masks [base::truncate()] when attached;
#'   a connection is passed to [base::truncate()].
#'
#' @return A character vector.
#' @export
truncate <- function(x, n, ellipsis = "...", ...) {
  if (inherits(x, "connection")) return(base::truncate(x, ...))
  ifelse(nchar(x) > n, paste0(substr(x, 1L, n - nchar(ellipsis)), ellipsis), x)
}
#' Pad text on the left
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param pad Padding character.
#'
#' @return A character vector padded to `width`.
#' @export
padleft <- function(x, width, pad = " ") {
  x <- as.character(x)
  n <- pmax(width - nchar(x), 0L)
  paste0(strrep(pad, n), x)
}
#' Pad text on the right
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param pad Padding character.
#'
#' @return A character vector padded to `width`.
#' @export
padright <- function(x, width, pad = " ") {
  x <- as.character(x)
  n <- pmax(width - nchar(x), 0L)
  paste0(x, strrep(pad, n))
}
#' Pad text on both sides
#'
#' @param x An atomic vector.
#' @param width Target width, in characters or rolling-window size depending on the function.
#' @param pad Padding character.
#'
#' @return A character vector padded to `width`.
#' @export
padcenter <- function(x, width, pad = " ") {
  x <- as.character(x)
  vapply(x, function(s) {
    n <- max(width - nchar(s), 0L)
    left_pad <- floor(n / 2)
    right_pad <- n - left_pad
    paste0(strrep(pad, left_pad), s, strrep(pad, right_pad))
  }, character(1), USE.NAMES = FALSE)
}
#' Test for a pattern match anywhere in the string
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A logical vector.
#' @export
containstext <- function(x, pattern, fixed = FALSE) grepl(pattern, x, fixed = fixed)
#' Test for a full-string pattern match
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A logical vector. A regex `pattern` is anchored as a whole
#'   (`^(?:pattern)$`), so alternatives such as `"a|b"` must match the full string.
#' @export
matchestext <- function(x, pattern, fixed = FALSE) {
  if (fixed) {
    return(!is.na(x) & x == pattern)
  }
  grepl(paste0("^(?:", pattern, ")$"), x)
}
#' Test whether strings start with a pattern
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A logical vector. A regex `pattern` is anchored as a whole
#'   (`^(?:pattern)`), so every alternative of `"a|b"` must start the string.
#' @export
startswith <- function(x, pattern, fixed = FALSE) {
  if (fixed) {
    return(startsWith(x, pattern))
  }
  grepl(paste0("^(?:", pattern, ")"), x)
}
#' Test whether strings end with a pattern
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A logical vector. A regex `pattern` is anchored as a whole
#'   (`(?:pattern)$`), so every alternative of `"a|b"` must end the string.
#' @export
endswith <- function(x, pattern, fixed = FALSE) {
  if (fixed) {
    return(endsWith(x, pattern))
  }
  grepl(paste0("(?:", pattern, ")$"), x)
}
#' Count pattern matches per string
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`). Several
#'   patterns are recycled element-wise against `x`.
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return An integer vector of length `max(length(x), length(pattern))`.
#' @examples
#' countmatch("a,b;c", c(",", ";"))
#' @export
countmatch <- function(x, pattern, fixed = FALSE) {
  if (length(pattern) == 1L) return(lengths(regmatches(x, gregexpr(pattern, x, fixed = fixed))))
  n <- max(length(x), length(pattern))
  as.integer(mapply(\(s, p) countmatch(s, p, fixed), rep_len(as.character(x), n), rep_len(pattern, n),
                    USE.NAMES = FALSE))
}
# regexpr()/gregexpr() output -> start/end matrix (NA where nothing matched)
.bt_startend <- function(m) {
  s <- as.integer(m)
  s[s < 0L] <- NA_integer_
  cbind(start = s, end = s + attr(m, "match.length") - 1L)
}
#' Position of the first pattern match
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return An integer matrix with one row per element of `x` and columns
#'   `start` and `end` (`NA` when there is no match). Previously the raw
#'   [regexpr()] result.
#' @examples
#' locate(c("xab", "z"), "ab")
#' @export
locate <- function(x, pattern, fixed = FALSE) .bt_startend(regexpr(pattern, x, fixed = fixed))
#' Positions of all pattern matches
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A list with one integer matrix per element of `x`, columns `start`
#'   and `end`, one row per match (zero rows when there is no match).
#'   Previously the raw [gregexpr()] result.
#' @export
locateall <- function(x, pattern, fixed = FALSE) {
  lapply(gregexpr(pattern, x, fixed = fixed), \(m) {
    r <- .bt_startend(m)
    if (identical(as.integer(m), -1L)) r[0L, , drop = FALSE] else r
  })
}
#' Extract the first pattern match
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param ... Passed to [regexpr()] (e.g. `fixed`, `perl`, `ignore.case`).
#'
#' @return A character vector the same length as `x`, `NA` where there is no
#'   match. Previously non-matches were dropped, so the result could be shorter.
#' @export
extract <- function(x, pattern, ...) {
  se <- .bt_startend(regexpr(pattern, x, ...))
  substring(as.character(x), se[, "start"], se[, "end"])
}
#' Extract all pattern matches
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param ... Additional arguments (unused, or passed through depending on the function).
#'
#' @return A list of character vectors of matches.
#' @export
extractall <- function(x, pattern, ...) regmatches(x, gregexpr(pattern, x, ...))
#' Extract a numeric value from text
#'
#' Returns the first number in each string (an optional leading `-`, digits,
#' and an optional decimal part). Digits separated by other text are not glued
#' together. A thousands group is recognised only when the separator (`","`, or
#' `"."` when `decimal = ","`) is followed by exactly three digits.
#'
#' @param x An atomic vector.
#' @param decimal Decimal mark, `"."` or `","`.
#'
#' @return A numeric vector, `NA` where `x` holds no number.
#' @examples
#' extractnum(c("2 x 500 mg", "1,5 g"), decimal = ",")
#' @export
extractnum <- function(x, decimal = ".") {
  g <- if (decimal == ",") "." else ","
  d <- paste0("[", decimal, "][0-9]+")
  p <- paste0("-?([0-9]{1,3}([", g, "][0-9]{3})+(?![0-9])(", d, ")?|[0-9]+(", d, ")?|", d, ")")
  num <- gsub(g, "", extract(x, p, perl = TRUE), fixed = TRUE)
  as.numeric(sub(decimal, ".", num, fixed = TRUE))
}
#' Extract an integer value from text
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
extractint <- function(x) as.integer(gsub("[^0-9-]+", "", x))
#' Extract text between two markers
#'
#' @param x An atomic vector.
#' @param left Left marker.
#' @param right Right marker.
#' @param fixed Treat `left` and `right` as literal strings (the default);
#'   `FALSE` reads them as regular expressions.
#'
#' @return A character vector: the text between the first `left` and the next
#'   `right`, `NA` when the markers are not found.
#' @examples
#' extractbetween("dose (5 mg) daily", "(", ")")
#' @export
extractbetween <- function(x, left, right, fixed = TRUE) {
  if (fixed) {
    esc <- \(s) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", s)
    left <- esc(left); right <- esc(right)
  }
  m <- regmatches(x, regexec(paste0(left, "(.*?)", right), x, perl = TRUE))
  vapply(m, \(z) if (length(z)) z[2L] else NA_character_, character(1))
}
#' Replace a pattern with replacement text
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param replacement Replacement text.
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#' @param all Replace every match (the default); `FALSE` replaces the first only.
#'
#' @return A character vector.
#' @export
replacetext <- function(x, pattern, replacement, fixed = FALSE, all = TRUE) {
  (if (all) gsub else sub)(pattern, replacement, x, fixed = fixed)
}

#' Recode values by lookup (alias)
#'
#' @param x An atomic vector.
#' @param old Existing value(s) to replace.
#' @param new Replacement value(s) matching `old` by position.
#'
#' @return See [replacevalues()].
#' @export
replaceall <- function(x, old, new) replacevalues(x, old, new)
#' Remove text matching a pattern
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A character vector.
#' @export
removetext <- function(x, pattern, fixed = FALSE) gsub(pattern, "", x, fixed = fixed)

#' Remove text matching a pattern (alias)
#'
#' @param x An atomic vector.
#' @param pattern A regular expression (or fixed string when `fixed = TRUE`).
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A character vector.
#' @export
removeall <- function(x, pattern, fixed = FALSE) gsub(pattern, "", x, fixed = fixed)
#' Split text on a separator
#'
#' @param x An atomic vector.
#' @param sep Separator string.
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A list of character vectors.
#' @export
splittext <- function(x, sep, fixed = FALSE) strsplit(x, sep, fixed = fixed)
#' First piece after splitting on a separator
#'
#' @param x An atomic vector.
#' @param sep Separator string.
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A character vector.
#' @export
splitfirst <- function(x, sep, fixed = FALSE) vapply(strsplit(x, sep, fixed = fixed), function(z) z[[1L]], character(1))
#' Last piece after splitting on a separator
#'
#' @param x An atomic vector.
#' @param sep Separator string.
#' @param fixed Use fixed (non-regex) matching instead of regular expressions.
#'
#' @return A character vector.
#' @export
splitlast <- function(x, sep, fixed = FALSE) vapply(strsplit(x, sep, fixed = fixed), function(z) utils::tail(z, 1L), character(1))
#' Concatenate values element-wise
#'
#' @param ... Additional arguments (unused, or passed through depending on the function).
#'
#' @return A character vector.
#' @export
jointext <- function(...) paste(..., sep = "")
#' Collapse a vector into a single string
#'
#' @param x An atomic vector.
#' @param sep Separator string.
#'
#' @return A single character string.
#' @export
collapsetext <- function(x, sep = "") paste(x, collapse = sep)
#' Test for blank (missing or empty) values
#'
#' @param x An atomic vector.
#'
#' @return A logical vector.
#' @export
isblank <- function(x) bt_is_blank(x)
#' Strip accents from text
#'
#' Fold accented Latin letters to their unaccented ASCII form
#' (`"café"` -> `"cafe"`), following ICU's `Latin-ASCII` mapping: covers the
#' Latin-1 Supplement and Latin Extended-A blocks, plus a few common extras
#' (`ß` -> `"ss"`, `Æ` -> `"AE"`, Romanian `ș`/`ț`). Characters with no
#' mapping, including non-Latin scripts, pass through unchanged. No Unicode
#' library dependency.
#'
#' @param x An atomic vector.
#'
#' @return A character vector the same length as `x`.
#' @seealso [transliterate()] for Greek and Cyrillic as well.
#' @examples
#' removeaccents(c("café", "naïve", "Zürich", "Kraków"))
#' @export
removeaccents <- function(x) bt_remove_accents(x)
#' Normalize Unicode text
#'
#' Puts text in Unicode normalization form C (composed: `"e"` + combining acute becomes one
#' character) or D (decomposed), so that strings that look the same compare equal. Base R has no
#' normalizer, so this uses a built-in canonical composition table covering Latin letters
#' (Latin-1 Supplement, Latin Extended-A/B and Latin Extended Additional); other characters pass
#' through unchanged.
#'
#' @param x An atomic vector.
#' @param form `"NFC"` (composed, the default) or `"NFD"` (decomposed).
#'
#' @return A UTF-8 character vector the same length as `x`.
#' @examples
#' x <- c("caf\u00e9", "cafe\u0301")
#' x[1] == x[2]
#' normalizeunicode(x)[1] == normalizeunicode(x)[2]
#' nchar(normalizeunicode(x, "NFD"))
#' @export
normalizeunicode <- function(x, form = c("NFC", "NFD")) bt_normalize_unicode(x, match.arg(form))
#' Normalize text encoding to UTF-8
#'
#' @param x An atomic vector.
#'
#' @return A character vector.
#' @export
normalizeencoding <- function(x) enc2utf8(x)
#' Transliterate text to ASCII
#'
#' Like [removeaccents()], but also romanises the Greek and Cyrillic blocks
#' (the Greek and Cyrillic spellings of `"Athena"` and `"Moskva"` fold to those
#' ASCII forms), following ICU's
#' `Any-Latin; Latin-ASCII` mapping. It also maps common non-letter symbols
#' to ASCII: the micro sign (U+00B5) to `"u"` (so a dose in micrograms reads `"ug"`), Arabic-Indic
#' and Persian digits to `0-9`, superscript digits, typographic quotes,
#' dashes, the ellipsis, the multiplication sign and non-breaking spaces.
#' Other non-Latin scripts (Han, Kana, Arabic letters, Hebrew, Devanagari,
#' Thai, ...) are left unchanged rather than guessed at. [removeaccents()]
#' only folds Latin diacritics. No Unicode library dependency.
#'
#' @param x An atomic vector.
#'
#' @return A character vector the same length as `x`.
#' @seealso [removeaccents()] for Latin only.
#' @examples
#' # "Zurich", Greek "Athena", Cyrillic "Moskva" (spelt via code points so
#' # this help page stays ASCII)
#' greek <- intToUtf8(c(0x391, 0x3b8, 0x3ae, 0x3bd, 0x3b1))
#' cyrillic <- intToUtf8(c(0x41c, 0x43e, 0x441, 0x43a, 0x432, 0x430))
#' transliterate(c("Zurich", greek, cyrillic))
#' @export
transliterate <- function(x) bt_transliterate(x)
#' Pairwise string distances
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#'
#' @return A numeric distance matrix (see [utils::adist()]).
#' @export
textdist <- function(x, y) utils::adist(x, y)
# index and edit distance of the nearest choice for each x
.bt_nearest <- function(x, choices) {
  d <- textdist(x, choices)
  i <- max.col(-d, ties.method = "first")
  list(i = i, d = d[cbind(seq_along(i), i)])
}
#' Nearest string match
#'
#' @param x An atomic vector.
#' @param choices Candidate strings to match against.
#' @param maxdist Largest edit distance accepted; farther matches give `NA`.
#'
#' @return A character vector of nearest matches (ties go to the first choice).
#' @seealso [similartext()] for the similarity score of that match.
#' @examples
#' nearesttext(c("paracetamol", "zzz"), c("paracetamol", "ibuprofen"), maxdist = 3)
#' @export
nearesttext <- function(x, choices, maxdist = Inf) {
  nn <- .bt_nearest(x, choices)
  out <- choices[nn$i]
  out[which(nn$d > maxdist)] <- NA
  out
}
#' Similarity to the nearest string match
#'
#' @param x An atomic vector.
#' @param choices Candidate strings to match against.
#' @param maxdist Largest edit distance accepted; farther matches give `NA`.
#'
#' @return A numeric vector in `[0, 1]`: `1 - d / max(nchar(x), nchar(match))`,
#'   where `d` is the edit distance to the match [nearesttext()] returns (1 is
#'   identical). Previously `similartext()` was an alias of [nearesttext()] and
#'   returned the match itself.
#' @examples
#' similartext(c("cat", "dog"), c("bat", "dog"))
#' @export
similartext <- function(x, choices, maxdist = Inf) {
  nn <- .bt_nearest(x, choices)
  s <- 1 - nn$d / pmax(nchar(x), nchar(choices[nn$i]), 1L)
  s[which(nn$d > maxdist)] <- NA
  s
}
#' Test for alphabetic-only strings
#'
#' @param x An atomic vector.
#'
#' @return A logical vector.
#' @export
isalpha <- function(x) grepl("^[[:alpha:]]+$", x)
#' Test for alphanumeric-only strings
#'
#' @param x An atomic vector.
#'
#' @return A logical vector.
#' @export
isalphanumeric <- function(x) grepl("^[[:alnum:]]+$", x)
#' Test whether text looks numeric
#'
#' @param x An atomic vector.
#'
#' @return A logical vector.
#' @export
isnumerictext <- function(x) grepl("^[+-]?([0-9]*[.])?[0-9]+$", x)
#' Test whether text looks like an integer
#'
#' @param x An atomic vector.
#'
#' @return A logical vector.
#' @export
isintegertext <- function(x) grepl("^[+-]?[0-9]+$", x)
#' Test whether text looks like an email address
#'
#' @param x An atomic vector.
#'
#' @return A logical vector.
#' @export
isemail <- function(x) grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", x)
#' Test whether text looks like a URL
#'
#' @param x An atomic vector.
#'
#' @return A logical vector: `TRUE` for strings starting with `http://`,
#'   `https://`, `ftp://` or a scheme-less `www.`.
#' @export
isurl <- function(x) grepl("^((https?|ftp)://|www\\.)[^[:space:]]", x)
#' Recode values by lookup (alias)
#'
#' @param x An atomic vector.
#' @param old Baseline data.frame ("before" state).
#' @param new Updated data.frame ("after" state), or replacement values when used for value substitution.
#'
#' @return See [replacevalues()].
#' @export
recode <- function(x, old, new) replacevalues(x, old, new)
#' Collapse values into named groups
#'
#' @param x An atomic vector.
#' @param groups Named list mapping a replacement label to the values it should collapse.
#'
#' @return `x` with values replaced by their group label.
#' @export
collapsevalues <- function(x, groups) {
  out <- x
  for (nm in names(groups)) out[x %in% groups[[nm]]] <- nm
  out
}

#' Multi-branch selection by condition
#'
#' For each position, take the label of the first condition that is `TRUE`
#' there. Conditions are a named list of equal-length logical vectors, in the
#' same shape as [collapsevalues()]'s `groups`: the name of an element is the
#' value used where that element is the first `TRUE`. Positions matching no
#' condition get `default`. `NA` in a condition counts as not matching.
#'
#' @param conditions A named list of equal-length logical vectors. Each name
#'   is the value returned where its vector is the first `TRUE`.
#' @param default Value for positions where no condition holds. Default `NA`.
#'
#' @return A vector as long as the conditions, holding matched labels and
#'   `default` elsewhere.
#' @export
#' @examples
#' x <- c(-3, 0, 4, 25)
#' casewhen(list(neg = x < 0, low = x < 10), default = "high")
casewhen <- function(conditions, default = NA) {
  if (!is.list(conditions) || length(conditions) == 0L) {
    stop("`conditions` must be a non-empty named list of logical vectors.", call. = FALSE)
  }
  nms <- names(conditions)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop("Every element of `conditions` must be named; the name is its output value.",
         call. = FALSE)
  }
  lens <- lengths(conditions)
  n <- lens[[1L]]
  if (any(lens != n)) {
    stop("All conditions must have the same length.", call. = FALSE)
  }
  for (i in seq_along(conditions)) {
    if (!is.logical(conditions[[i]])) {
      stop(sprintf("Condition '%s' is not a logical vector.", nms[[i]]), call. = FALSE)
    }
  }
  out <- rep_len(default, n)
  assigned <- logical(n)
  for (i in seq_along(conditions)) {
    hit <- conditions[[i]] & !assigned
    hit[is.na(hit)] <- FALSE
    if (any(hit)) {
      out[hit] <- nms[[i]]
      assigned[hit] <- TRUE
    }
  }
  out
}
#' Rows where parsing failed
#'
#' @param x An atomic vector.
#' @param fun Function applied to each element, column, or group.
#' @param ... Additional arguments (unused, or passed through depending on the function).
#'
#' Values declared missing through an `na` argument passed in `...` are not failures.
#'
#' @return A basetable of the failed indices and values.
#' @examples
#' parsefailures(c("72", "ND", "7x"), parseint, na = "ND")
#' @export
parsefailures <- function(x, fun, ...) {
  parsed <- tryCatch(fun(x, ...), error = function(e) rep(NA, length(x)))
  failed <- is.na(parsed) & !is.na(x) & !x %in% list(...)[["na"]]
  bt_as_data_table(data.frame(index = which(failed), value = x[failed], stringsAsFactors = FALSE))
}
#' Parse text as integers
#'
#' @param x An atomic vector.
#' @param na Values treated as missing before parsing.
#' @param strict Raise an error if any non-missing value fails to parse.
#'
#' @return An integer vector. Values with a fractional part (`"72.5"`) are failures (`NA`), not
#'   truncated.
#' @export
parseint <- function(x, na = character(), strict = FALSE) {
  x[x %in% na] <- NA
  v <- suppressWarnings(as.numeric(x))
  out <- suppressWarnings(as.integer(v))
  out[v != trunc(v)] <- NA
  if (strict && any(!is.na(x) & is.na(out))) stop("Parse failure.", call. = FALSE)
  out
}
#' Parse text as numbers
#'
#' @param x An atomic vector.
#' @param decimal Decimal mark used in the input strings.
#' @param grouping Thousands-grouping mark used in the input strings; `","` by default, or
#'   `"."` when `decimal = ","`. `""` means no grouping mark.
#' @param na Values treated as missing before parsing.
#' @param strict Raise an error if any non-missing value fails to parse.
#'
#' @return A numeric vector.
#' @examples
#' parsenum(c("1,234.5", "4.8"))
#' parsenum(c("1.234,5", "4,8"), decimal = ",")
#' parsenum("1 234,5", decimal = ",", grouping = " ")
#' @export
parsenum <- function(x, decimal = ".", grouping = if (decimal == ",") "." else ",",
                     na = character(), strict = FALSE) {
  x[x %in% na] <- NA
  if (nzchar(grouping)) x <- gsub(grouping, "", x, fixed = TRUE)
  if (decimal != ".") x <- sub(decimal, ".", x, fixed = TRUE)
  out <- suppressWarnings(as.numeric(x))
  if (strict && any(!is.na(x) & is.na(out))) stop("Parse failure.", call. = FALSE)
  out
}
#' Parse text as logicals
#'
#' @param x An atomic vector.
#' @param na Values treated as missing before parsing.
#' @param strict Raise an error if any non-missing value fails to parse.
#' @param true,false Spellings read as `TRUE` and `FALSE`, matched ignoring case and surrounding
#'   spaces.
#'
#' @return A logical vector.
#' @examples
#' parselogical(c("TRUE", "f", "1"))
#' parselogical(c("Yes", "non", "Y"), true = c("yes", "oui", "y"), false = c("no", "non", "n"))
#' @export
parselogical <- function(x, na = character(), strict = FALSE, true = c("true", "t", "1"),
                         false = c("false", "f", "0")) {
  x[x %in% na] <- NA
  map <- stats::setNames(rep(c(TRUE, FALSE), c(length(true), length(false))), tolower(c(true, false)))
  out <- unname(map[tolower(trimws(x))])
  if (strict && any(!is.na(x) & is.na(out))) stop("Parse failure.", call. = FALSE)
  out
}
#' Parse text as dates, trying multiple formats
#'
#' @param x An atomic vector.
#' @param formats Candidate format strings tried in order.
#' @param tz Time zone used when parsing.
#' @param strict Raise an error if any non-missing value fails to parse.
#'
#' @return A Date vector.
#' @export
parsedate <- function(x, formats, tz = "UTC", strict = FALSE) {
  out <- rep(as.Date(NA), length(x))
  for (fmt in formats) {
    idx <- is.na(out) & !is.na(x)
    if (!any(idx)) break
    parsed <- as.Date(x[idx], format = fmt)
    out[idx] <- ifelse(is.na(parsed), out[idx], parsed)
  }
  if (strict && any(!is.na(x) & is.na(out))) stop("Parse failure.", call. = FALSE)
  out
}
#' Parse text as date-times, trying multiple formats
#'
#' @param x An atomic vector.
#' @param formats Candidate format strings tried in order.
#' @param tz Time zone used when parsing.
#' @param strict Raise an error if any non-missing value fails to parse.
#'
#' @return A POSIXct vector.
#' @export
parsedatetime <- function(x, formats, tz = "UTC", strict = FALSE) {
  out <- rep(as.POSIXct(NA, tz = tz), length(x))
  for (fmt in formats) {
    idx <- is.na(out) & !is.na(x)
    if (!any(idx)) break
    parsed <- as.POSIXct(x[idx], format = fmt, tz = tz)
    out[idx] <- ifelse(is.na(parsed), out[idx], parsed)
  }
  if (strict && any(!is.na(x) & is.na(out))) stop("Parse failure.", call. = FALSE)
  out
}
#' Parse a percentage string as a number
#'
#' @param x An atomic vector.
#' @param strict Raise an error if any non-missing value fails to parse.
#' @param decimal Decimal mark used in the input strings, as in [parsenum()].
#'
#' @return A numeric vector of proportions: values ending in `%` are divided by 100, values
#'   without `%` are taken as already proportions.
#' @examples
#' parsepercent(c("23.9%", "0.239", "87,5 %"))
#' parsepercent("87,5%", decimal = ",")
#' @export
parsepercent <- function(x, strict = FALSE, decimal = ".") {
  p <- grepl("%\\s*$", x)
  parsenum(sub("\\s*%\\s*$", "", x), decimal = decimal, strict = strict) / ifelse(p, 100, 1)
}
#' Parse a currency string as a number
#'
#' Removes any currency symbol (`$`, the euro and pound signs, and every other Unicode currency
#' sign), spaces, and a currency code or abbreviation written before or after the amount
#' (`MAD`, `EUR`, `Dhs`), then parses the rest with [parsenum()].
#'
#' @param x An atomic vector.
#' @param strict Raise an error if any non-missing value fails to parse.
#' @param decimal,grouping Decimal and grouping marks, as in [parsenum()].
#'
#' @return A numeric vector.
#' @examples
#' parsecurrency(c("$1,250", "MAD 1,250", "1,250.50 USD"))
#' parsecurrency(c("1 250,00 \u20ac", "-1.250 Dhs"), decimal = ",")
#' @export
parsecurrency <- function(x, strict = FALSE, decimal = ".",
                          grouping = if (decimal == ",") "." else ",") {
  x <- gsub("[\\p{Sc}\\s\\p{Zs}]+", "", x, perl = TRUE)
  x <- gsub("^\\p{L}+\\.?|\\p{L}+\\.?$", "", x, perl = TRUE)
  parsenum(x, decimal = decimal, grouping = grouping, strict = strict)
}
#' Convert selected columns with a function
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param fun Function applied to each element, column, or group.
#' @param ... Additional arguments (unused, or passed through depending on the function).
#'
#' @return `data` with the selected columns converted.
#' @export
convertcols <- function(data, cols, fun, ...) applycols(data, cols = cols, fun = function(x, ...) fun(x, ...), ...)
#' Collapse factor levels into named groups
#'
#' @param x An atomic vector.
#' @param groups Named list mapping a replacement label to the values it should collapse.
#'
#' @return A factor with levels collapsed when `x` is a factor (new levels in
#'   the order they first appear in `levels(x)`), otherwise a character vector.
#' @export
collapselevels <- function(x, groups) {
  if (!is.factor(x)) return(collapsevalues(as.character(x), groups))
  lv <- collapsevalues(levels(x), groups)
  factor(lv[x], levels = unique(lv))
}
#' Lump infrequent values into "Other"
#'
#' @param x An atomic vector.
#' @param n Integer count.
#' @param other Label used for values outside the top `n`.
#'
#' @return A factor when `x` is a factor (kept levels in their original order,
#'   then `other`), otherwise a character vector.
#' @export
lump <- function(x, n = 5, other = "Other") {
  tab <- sort(table(x), decreasing = TRUE)
  keep <- names(tab)[seq_len(min(n, length(tab)))]
  out <- as.character(x)
  out[!out %in% keep] <- other
  if (!is.factor(x)) return(out)
  lv <- levels(x)[levels(x) %in% keep]
  factor(out, levels = if (any(out %in% other)) c(lv, other) else lv)
}
#' Reorder factor levels
#'
#' @param x An atomic vector.
#' @param by Levels to put first, in this order. Levels not listed keep their
#'   relative order after them.
#'
#' @return A factor with reordered levels.
#' @export
reorderlevels <- function(x, by) {
  lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x)))
  factor(x, levels = c(by, setdiff(lv, by)))
}
#' Add levels to a factor
#'
#' @param x An atomic vector.
#' @param levels Character vector of factor levels.
#'
#' @return A factor including the additional levels.
#' @export
expandlevels <- function(x, levels) factor(x, levels = unique(c(base::levels(x), levels)))
nalevel <- function(x, value = "Missing") ifelse(is.na(x), value, as.character(x))
#' Extract the year
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
year <- function(x) as.integer(format(as.Date(x), "%Y"))
#' Extract the month
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
month <- function(x) as.integer(format(as.Date(x), "%m"))
#' Extract the day of month
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
day <- function(x) as.integer(format(as.Date(x), "%d"))
#' Extract the weekday name
#'
#' @param x An atomic vector.
#'
#' @return A character vector.
#' @export
weekday <- function(x) weekdays(as.Date(x))
#' Extract the day of year
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
yearday <- function(x) as.integer(format(as.Date(x), "%j"))
#' Extract the week of year
#'
#' Weeks start on `week_start` and week 1 begins on the first such day of the
#' year; earlier days are week 0. With `week_start = 1` this is `%W` of
#' [strftime()], with `week_start = 7` it is `%U`. This is not the ISO 8601
#' week number (`%V`).
#'
#' @param x An atomic vector.
#' @param week_start Day the week starts on, 1 (Monday, default, as ISO 8601)
#'   to 7 (Sunday). [floordate()] uses the same default.
#'
#' @return An integer vector.
#' @export
week <- function(x, week_start = 1L) {
  d <- as.Date(x)
  wd <- (as.integer(format(d, "%u")) - week_start) %% 7L
  (as.integer(format(d, "%j")) + 6L - wd) %/% 7L
}
#' Extract the calendar quarter
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
quarter <- function(x) (month(x) - 1L) %/% 3L + 1L
#' Extract the hour
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
hour <- function(x) as.integer(format(as.POSIXct(x), "%H"))
#' Extract the minute
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
minute <- function(x) as.integer(format(as.POSIXct(x), "%M"))
#' Extract the second
#'
#' @param x An atomic vector.
#'
#' @return An integer vector.
#' @export
second <- function(x) as.integer(format(as.POSIXct(x), "%S"))
bt_floor_date <- function(d, unit, week_start = 1L) {
  switch(
    unit,
    day = d,
    week = d - (as.integer(format(d, "%u")) - week_start) %% 7L,
    month = as.Date(format(d, "%Y-%m-01")),
    year = as.Date(format(d, "%Y-01-01"))
  )
}

bt_ceiling_date <- function(d, unit) {
  switch(
    unit,
    day = d,
    week = bt_floor_date(d, "week") + 7L,
    month = {
      first_of_month <- bt_floor_date(d, "month")
      out <- vapply(first_of_month, function(fd) {
        if (is.na(fd)) return(NA_real_)
        as.numeric(seq.Date(as.Date(fd, origin = "1970-01-01"), by = "1 month", length.out = 2L)[2L])
      }, numeric(1))
      as.Date(out, origin = "1970-01-01")
    },
    year = as.Date(paste0(as.integer(format(d, "%Y")) + 1L, "-01-01"))
  )
}

bt_add_months_one <- function(day, n_months, invalid) {
  if (is.na(day) || is.na(n_months)) {
    return(NA_real_)
  }
  y <- as.integer(format(day, "%Y"))
  m <- as.integer(format(day, "%m"))
  dom <- as.integer(format(day, "%d"))
  total <- (y * 12L + (m - 1L)) + n_months
  ty <- total %/% 12L
  tm <- total %% 12L + 1L
  first_of_target <- as.Date(sprintf("%d-%02d-01", ty, tm))
  days_in_target <- as.integer(format(seq.Date(first_of_target, by = "1 month", length.out = 2L)[2L] - 1L, "%d"))

  if (dom <= days_in_target) {
    return(as.numeric(first_of_target + dom - 1L))
  }

  switch(
    invalid,
    previous = as.numeric(first_of_target + days_in_target - 1L),
    `next` = as.numeric(first_of_target + dom - 1L),
    missing = NA_real_,
    error = stop(sprintf("Adding %d month(s) to %s produces an invalid date.", n_months, day), call. = FALSE)
  )
}

bt_as_datetime <- function(x) {
  if (inherits(x, "POSIXct")) {
    return(x)
  }
  as.POSIXct(as.Date(x))
}

#' Round a date down to a unit
#'
#' @param x An atomic vector.
#' @param unit Time unit to round to.
#' @param week_start Day a week starts on for `unit = "week"`, 1 (Monday,
#'   default) to 7 (Sunday), as in [week()].
#'
#' @return A Date vector.
#' @export
floordate <- function(x, unit = c("day", "week", "month", "year"), week_start = 1L) {
  bt_floor_date(as.Date(x), match.arg(unit), week_start)
}
#' Round a date up to a unit
#'
#' @param x An atomic vector.
#' @param unit Time unit to round to.
#'
#' @return A Date vector.
#' @export
ceilingdate <- function(x, unit = c("day", "week", "month", "year")) {
  bt_ceiling_date(as.Date(x), match.arg(unit))
}
#' Round a date to the nearest unit
#'
#' @param x An atomic vector.
#' @param unit Time unit to round to.
#'
#' @return A Date vector.
#' @export
rounddate <- function(x, unit = c("day", "week", "month", "year")) {
  unit <- match.arg(unit)
  d <- as.Date(x)
  fl <- bt_floor_date(d, unit)
  ce <- bt_ceiling_date(d, unit)
  closer_to_floor <- (as.numeric(d) - as.numeric(fl)) <= (as.numeric(ce) - as.numeric(d))
  as.Date(ifelse(closer_to_floor, as.numeric(fl), as.numeric(ce)), origin = "1970-01-01")
}
#' Add days to a date
#'
#' @param x An atomic vector.
#' @param n Integer count.
#'
#' @return A Date vector.
#' @export
adddays <- function(x, n) as.Date(x) + n
#' Add weeks to a date
#'
#' @param x An atomic vector.
#' @param n Integer count.
#'
#' @return A Date vector.
#' @export
addweeks <- function(x, n) as.Date(x) + 7 * n
#' Add months to a date
#'
#' @param x An atomic vector.
#' @param n Integer count.
#' @param invalid How to handle an invalid resulting date.
#'
#' @return A Date vector.
#' @export
addmonths <- function(x, n, invalid = c("previous", "next", "missing", "error")) {
  invalid <- match.arg(invalid)
  d <- as.Date(x)
  n <- rep_len(as.integer(n), length(d))
  out <- vapply(seq_along(d), function(i) bt_add_months_one(d[i], n[i], invalid), numeric(1))
  as.Date(out, origin = "1970-01-01")
}
#' Add years to a date
#'
#' @param x An atomic vector.
#' @param n Integer count.
#' @param invalid How to handle an invalid resulting date.
#'
#' @return A Date vector.
#' @export
addyears <- function(x, n, invalid = c("previous", "next", "missing", "error")) {
  addmonths(x, as.integer(n) * 12L, invalid = match.arg(invalid))
}
#' Difference between two dates
#'
#' Returns `x - y`: positive when `x` is later than `y`. Put the later date
#' first, as in `datediff(end, start)`, to get an elapsed time.
#'
#' @param x Dates or date-times (Date, POSIXct, or text that parses as one):
#'   the date the difference is taken from.
#' @param y Dates or date-times subtracted from `x`.
#' @param units Unit of the result, as in [difftime()]: `"days"` (default),
#'   `"weeks"`, `"hours"`, `"mins"`, `"secs"` or `"auto"`.
#'
#' @return A numeric vector, `x - y` in `units`.
#' @export
#' @examples
#' datediff(as.Date("2020-01-10"), as.Date("2020-01-01"))  # 9
#' datediff(as.Date("2020-01-01"), as.Date("2020-01-10"))  # -9
datediff <- function(x, y, units = "days") {
  as.numeric(difftime(bt_as_datetime(x), bt_as_datetime(y), units = units))
}
#' Sequence of dates
#'
#' @param from Start date.
#' @param to End date, or target range for rescaling.
#' @param by Character vector of column names identifying groups or join keys.
#' @param length.out Desired sequence length.
#'
#' @return A Date vector.
#' @export
dateseq <- function(from, to, by = "day", length.out = NULL) {
  if (!is.null(length.out)) {
    return(seq.Date(as.Date(from), as.Date(to), length.out = length.out))
  }
  seq.Date(as.Date(from), as.Date(to), by = by)
}
#' Test whether a date falls within a range
#'
#' @param x An atomic vector.
#' @param start Start bound (inclusive).
#' @param end End bound (inclusive).
#'
#' @return A logical vector.
#' @export
betweendates <- function(x, start, end) as.Date(x) >= as.Date(start) & as.Date(x) <= as.Date(end)
#' Rescale a vector to a new range
#'
#' @param x An atomic vector.
#' @param to End date, or target range for rescaling.
#'
#' @return A rescaled numeric vector.
#' @export
rescale <- function(x, to = c(0, 1)) {
  rng <- range(x, na.rm = TRUE)
  (x - rng[1L]) / diff(rng) * diff(to) + to[1L]
}
#' Standardize a vector to mean 0, SD 1
#'
#' @param x An atomic vector.
#'
#' @return A standardized numeric vector.
#' @export
standardize <- function(x) (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
#' Center a vector at its mean
#'
#' @param x An atomic vector.
#'
#' @return A centered numeric vector.
#' @export
center <- function(x) x - mean(x, na.rm = TRUE)
clamp <- function(x, lower = -Inf, upper = Inf) pmin(pmax(x, lower), upper)
#' Winsorize a vector at given quantiles
#'
#' @param x An atomic vector.
#' @param probs Quantile probabilities.
#'
#' @return A winsorized numeric vector.
#' @export
winsorize <- function(x, probs = c(0.01, 0.99)) {
  qs <- stats::quantile(x, probs = probs, na.rm = TRUE)
  clamp(x, qs[[1L]], qs[[2L]])
}
#' Bin a vector into quantile groups
#'
#' @param x An atomic vector.
#' @param n Integer count.
#'
#' @return A factor of quantile bins. When ties make some quantiles equal,
#'   duplicate breaks are dropped and fewer than `n` groups are returned, with
#'   a warning.
#' @export
quantilegroup <- function(x, n = 5) {
  br <- stats::quantile(x, probs = seq(0, 1, length.out = n + 1L), na.rm = TRUE)
  ub <- unique(br)
  if (length(ub) < length(br)) {
    warning(sprintf("`quantilegroup()`: tied quantiles; %d groups instead of %d.",
                    max(1L, length(ub) - 1L), n), call. = FALSE)
  }
  # a single distinct value: cut() needs a count of intervals, not one break
  cut(x, breaks = if (length(ub) == 1L) 1L else ub, include.lowest = TRUE)
}
#' Period-over-period percent change
#'
#' @param x An atomic vector.
#'
#' @return A numeric vector of percent changes.
#' @export
percentchange <- function(x) c(NA, diff(x) / utils::head(x, -1L) * 100)
#' Assert that required column names are present
#'
#' @param data A data.frame.
#' @param names Required column names.
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
assertnames <- function(data, names) {
  miss <- setdiff(names, base::names(bt_as_data_frame(data)))
  if (length(miss)) stop("Missing required names: ", paste(miss, collapse = ", "), ".", call. = FALSE)
  invisible(data)
}

# Row condition evaluated in `data`, falling back to the caller's frame `env`;
# NA kept so the caller can apply its `na` rule.
bt_rowcond <- function(expr, data, env) {
  v <- eval(expr, bt_data_mask(data, env))
  if (!is.logical(v) || length(v) != nrow(data)) {
    stop("Expression must evaluate to a logical vector with one value per row.", call. = FALSE)
  }
  v
}

# Flag values failing a check: `bad` is the check, NA in `x` passes or fails per `na`.
bt_flag <- function(bad, x, na) {
  bad[is.na(bad)] <- FALSE
  if (na == "fail") bad | is.na(x) else bad & !is.na(x)
}
#' Assert that a row-wise condition holds for every row
#'
#' @param data A data.frame.
#' @param condition A logical expression evaluated in the context of `data`,
#'   then of the calling frame. A row where it is `NA` fails.
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
assertrows <- function(data, condition) {
  df <- bt_as_data_frame(data)
  cond <- bt_rowcond(substitute(condition), df, parent.frame())
  if (!all(cond %in% TRUE)) stop("Some rows failed the assertion.", call. = FALSE)
  invisible(data)
}
#' Assert that a column only contains allowed values
#'
#' @param data A data.frame.
#' @param column Name of a single column.
#' @param allowed Vector of permitted values.
#' @param na How a missing value is judged: `"pass"` (default, ignored) or
#'   `"fail"` (treated as a violation). The default is `"pass"` because this
#'   check is about values that are present; missingness is checked by
#'   [assertcomplete()].
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
assertvalues <- function(data, column, allowed, na = c("pass", "fail")) {
  df <- bt_as_data_frame(data)
  column <- bt_resolve_cols(df, column)
  if (length(column) != 1L) stop("`column` must be one column.", call. = FALSE)
  x <- df[[column]]
  bad <- bt_flag(!x %in% allowed, x, match.arg(na))
  if (any(bad)) stop("Some values are not allowed.", call. = FALSE)
  invisible(data)
}
#' Assert that a column falls within a numeric range
#'
#' @param data A data.frame.
#' @param column Name of a single column.
#' @param lower Lower bound.
#' @param upper Upper bound.
#' @param na How a missing value is judged: `"pass"` (default, ignored) or
#'   `"fail"` (treated as a violation). The default is `"pass"` because this
#'   check is about values that are present; missingness is checked by
#'   [assertcomplete()].
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
assertrange <- function(data, column, lower, upper, na = c("pass", "fail")) {
  df <- bt_as_data_frame(data)
  column <- bt_resolve_cols(df, column)
  x <- df[[column]]
  if (any(bt_flag(x < lower | x > upper, x, match.arg(na)))) stop("Values out of range.", call. = FALSE)
  invisible(data)
}
#' Assert that a column has an expected class
#'
#' @param data A data.frame.
#' @param column Name of a single column, or a named character vector
#'   `c(col = "class")` checking several columns at once (then omit `class`).
#' @param class Class name to check against.
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
#' @examples
#' d <- data.frame(v = 1, g = "a")
#' asserttype(d, "v", "numeric")
#' asserttype(d, c(v = "numeric", g = "character"))
asserttype <- function(data, column, class) {
  df <- bt_as_data_frame(data)
  if (missing(class)) { class <- unname(column); column <- names(column) }
  column <- bt_resolve_cols(df, column)
  ok <- mapply(\(cl, nm) inherits(df[[nm]], cl), class, column)
  if (!all(ok)) {
    got <- vapply(column[!ok], \(nm) bt_mode(df[[nm]]), character(1))
    stop("Unexpected type: ", paste(sprintf("`%s` is %s, not %s", column[!ok], got, class[!ok]),
                                    collapse = "; "), ".", call. = FALSE)
  }
  invisible(data)
}
#' Assert that selected columns are unique
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
assertunique <- function(data, cols) {
  if (anyDuplicated(bt_as_data_frame(data)[, bt_resolve_cols(bt_as_data_frame(data), cols), drop = FALSE])) stop("Values are not unique.", call. = FALSE)
  invisible(data)
}
#' Assert that there are no missing values
#'
#' @param data A data.frame.
#' @param cols Character vector of column names.
#' @param blank Treat blank strings (`""` or whitespace only) as missing.
#'
#' @return `data`, invisibly, if the assertion passes.
#' @export
assertcomplete <- function(data, cols = NULL, blank = TRUE) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) df <- df[, bt_resolve_cols(df, cols), drop = FALSE]
  miss <- vapply(df, \(x) {
    if (blank && (is.character(x) || is.factor(x))) bt_is_blank(x) else is.na(x)
  }, logical(nrow(df)))
  miss <- matrix(miss, nrow(df))
  if (any(miss)) {
    stop(sprintf("Missing values found in %d row(s), column(s): %s.", sum(rowSums(miss) > 0),
                 paste(names(df)[colSums(miss) > 0], collapse = ", ")), call. = FALSE)
  }
  invisible(data)
}
#' Rows that fail a condition
#'
#' @param data A data.frame.
#' @param condition A logical expression evaluated in the context of `data`,
#'   then of the calling frame.
#' @param na How a row where `condition` is `NA` is judged: `"fail"` (default,
#'   the row is returned) or `"pass"` (the row is left out). The default is
#'   `"fail"`, as in [assertrows()], because an edit check should not silently
#'   drop rows it cannot evaluate.
#'
#' @return The rows of `data` for which `condition` is `FALSE` (and `NA` when
#'   `na = "fail"`).
#' @export
invalidrows <- function(data, condition, na = c("fail", "pass")) {
  df <- bt_as_data_frame(data)
  cond <- bt_rowcond(substitute(condition), df, parent.frame())
  bt_as_data_table(df[bt_flag(!cond, cond, match.arg(na)), , drop = FALSE])
}
#' Rows whose value is not in the allowed set
#'
#' @param data A data.frame.
#' @param column Name of a single column.
#' @param allowed Vector of permitted values.
#' @param na How a missing value is judged: `"pass"` (default, ignored) or
#'   `"fail"` (treated as a violation). The default is `"pass"` because this
#'   check is about values that are present; missingness is checked by
#'   [assertcomplete()].
#'
#' @return The rows of `data` with disallowed values.
#' @export
invalidvalues <- function(data, column, allowed, na = c("pass", "fail")) {
  df <- bt_as_data_frame(data)
  x <- df[[bt_resolve_cols(df, column)]]
  bt_as_data_table(df[bt_flag(!x %in% allowed, x, match.arg(na)), , drop = FALSE])
}
#' Rows whose value falls outside a range
#'
#' @param data A data.frame.
#' @param column Name of a single column.
#' @param lower Lower bound.
#' @param upper Upper bound.
#' @param na How a missing value is judged: `"pass"` (default, ignored) or
#'   `"fail"` (treated as a violation). The default is `"pass"` because this
#'   check is about values that are present; missingness is checked by
#'   [assertcomplete()].
#'
#' @return The rows of `data` outside `[lower, upper]`.
#' @export
outofrange <- function(data, column, lower, upper, na = c("pass", "fail")) {
  df <- bt_as_data_frame(data)
  x <- df[[bt_resolve_cols(df, column)]]
  bt_as_data_table(df[bt_flag(x < lower | x > upper, x, match.arg(na)), , drop = FALSE])
}
#' Compare two tables for equality
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#' @param ignoreorder Ignore row order when comparing.
#' @param ignorerownames Ignore row names when comparing.
#' @param tolerance Numeric join/comparison tolerance.
#'
#' @return A single logical value.
#' @export
equaldata <- function(x, y, ignoreorder = FALSE, ignorerownames = TRUE, tolerance = sqrt(.Machine$double.eps)) {
  x_df <- bt_as_data_frame(x); y_df <- bt_as_data_frame(y)
  if (ignoreorder) {
    x_df <- x_df[do.call(order, x_df), , drop = FALSE]
    y_df <- y_df[do.call(order, y_df), , drop = FALSE]
  }
  isTRUE(all.equal(x_df, y_df, tolerance = tolerance, check.attributes = !ignorerownames))
}
#' Test whether two tables share the same column names
#'
#' @param x An atomic vector.
#' @param y An atomic vector, data.frame, or basetable, depending on the function.
#'
#' @return A single logical value.
#' @export
sameschema <- function(x, y) identical(names(bt_as_data_frame(x)), names(bt_as_data_frame(y)))
#' Compare column names and classes of two tables
#'
#' @param x,y Data frames or basetables to compare.
#'
#' @return A basetable with one row per column of either table: `in_x`,
#'   `in_y`, and the column class (first element of [class()], so a `Date`
#'   shows as `"Date"`) in `type_x` and `type_y`.
#' @export
compareschema <- function(x, y) {
  x_df <- bt_as_data_frame(x); y_df <- bt_as_data_frame(y)
  cols <- union(names(x_df), names(y_df))
  cl <- \(df) vapply(cols, \(nm) if (nm %in% names(df)) bt_mode(df[[nm]]) else NA_character_, "")
  bt_as_data_table(data.frame(
    column = cols, in_x = cols %in% names(x_df), in_y = cols %in% names(y_df),
    type_x = cl(x_df), type_y = cl(y_df), stringsAsFactors = FALSE
  ))
}
#' Rows present in `new` but not in `old`
#'
#' @param old Baseline data.frame ("before" state).
#' @param new Updated data.frame ("after" state), or replacement values when used for value substitution.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return The added rows.
#' @export
addedrows <- function(old, new, by = NULL) {
  old_df <- bt_as_data_frame(old); new_df <- bt_as_data_frame(new)
  if (is.null(by)) return(bt_as_data_table(setdiff(new_df, old_df)))
  by <- bt_resolve_cols(old_df, by); bt_resolve_cols(new_df, by)
  antimerge(new_df, old_df, by = by)
}
#' Rows present in `old` but not in `new`
#'
#' @param old Baseline data.frame ("before" state).
#' @param new Updated data.frame ("after" state), or replacement values when used for value substitution.
#' @param by Character vector of column names identifying groups or join keys.
#'
#' @return The removed rows.
#' @export
removedrows <- function(old, new, by = NULL) addedrows(new, old, by = by)
#' Rows whose values changed between two snapshots
#'
#' @param old Baseline data.frame ("before" state).
#' @param new Updated data.frame ("after" state), or replacement values when used for value substitution.
#' @param by Character vector of key columns; keys must be unique in `old`
#'   and in `new`.
#'
#' @return The rows whose key is in both tables and whose shared columns
#'   differ, with both versions suffixed `.old`/`.new`.
#' @export
changedrows <- function(old, new, by = NULL) {
  old_df <- bt_as_data_frame(old); new_df <- bt_as_data_frame(new)
  if (is.null(by)) return(bt_as_data_table(setdiff(rbind(old_df, new_df), intersect(old_df, new_df))))
  by <- bt_resolve_cols(old_df, by); bt_resolve_cols(new_df, by)
  dup <- c(old = anyDuplicated(old_df[by]) > 0L, new = anyDuplicated(new_df[by]) > 0L)
  if (any(dup)) {
    stop("Duplicated keys (", paste(by, collapse = ", "), ") in `",
         paste(names(dup)[dup], collapse = "` and `"), "`; keys must be unique.", call. = FALSE)
  }

  merged <- bt_as_data_frame(merge(old_df, new_df, by = by, suffixes = c(".old", ".new"), all = FALSE))
  compare_cols <- intersect(setdiff(names(old_df), by), setdiff(names(new_df), by))

  if (length(compare_cols) == 0L) {
    return(bt_as_data_table(merged[0L, , drop = FALSE]))
  }

  changed <- rep(FALSE, nrow(merged))
  for (col in compare_cols) {
    old_vals <- merged[[paste0(col, ".old")]]
    new_vals <- merged[[paste0(col, ".new")]]
    changed <- changed | (!(is.na(old_vals) & is.na(new_vals)) & (is.na(old_vals) | is.na(new_vals) | old_vals != new_vals))
  }

  bt_as_data_table(merged[changed, , drop = FALSE])
}
#' Compare the columns of two tables
#'
#' @param old Baseline data.frame ("before" state).
#' @param new Updated data.frame ("after" state), or replacement values when used for value substitution.
#'
#' @return See [compareschema()].
#' @export
changedcols <- function(old, new) compareschema(old, new)
