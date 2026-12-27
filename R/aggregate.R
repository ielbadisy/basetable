#' Aggregate values by group
#'
#' Compute grouped summaries for one or more value columns. When \code{data} is a
#' single file path, the file is scanned once and only the grouping and value
#' fields are extracted, without materialising the other columns.
#' @param data A data frame, or a single path to a delimited text file for the fused one-pass file mode.
#' @param by Character vector of grouping columns.
#' @param value Optional character vector of value columns to summarize.
#' @param fun Summary function applied to each value column: a function, its name as a string, or
#'   several as a list (\code{list(mean, sd)}, named to set the column suffix) or character vector;
#'   with several, output columns are named \code{<value>_<fun>} (\code{length} is shown as
#'   \code{n}). In file mode this is one or more of \code{"sum"}, \code{"mean"}, \code{"var"}, \code{"sd"}, \code{"min"}, \code{"max"}, \code{"n"}, given as strings or as the functions themselves (\code{mean}, \code{list(mean, sd)}), and defaults to \code{"sum"}.
#'   \code{length} (or \code{"n"}) is the number of rows in each group, missing values included,
#'   in memory and in file mode alike and whatever \code{na.rm}; \code{sum(!is.na(x))} counts
#'   non-missing values.
#' @param ... Additional arguments passed to \code{fun}; in file mode, reader options such as \code{where}, \code{delim}, \code{n_threads}, \code{encoding} (as in \code{\link{btread}}), and \code{col_types} (a named vector typing the \code{by} columns, e.g. \code{c(id = "character")}).
#' @param na.rm Whether to remove missing values before summarizing (defaults to \code{TRUE} in file mode). A custom \code{fun} receives \code{na.rm} when it has an \code{na.rm} argument, or through \code{...} when \code{na.rm} is set explicitly.
#' @param sort Whether to sort output rows by group.
#' @details basetable's `aggregate()` masks [stats::aggregate()] when the
#'   package is attached. Calls written for [stats::aggregate()] are passed to
#'   it unchanged: a formula (`aggregate(y ~ g, data = d, FUN = mean)`), a
#'   vector or time series as first argument, a list as `by`, or any of the
#'   stats-only arguments `x`, `formula`, `FUN`, `simplify`, `drop`, `subset`,
#'   `na.action`, `nfrequency`, `ndeltat`, `ts.eps`.
#'
#'   In file mode, `where` filters rows during the pass: a character vector of
#'   `"<col> <op> <literal>"` conditions, all of which must hold, with `op` one
#'   of `<`, `<=`, `>`, `>=`, `==`, `!=`. A quoted literal is compared as text
#'   (`"id == '007'"`), an unquoted number as a number. Text is ordered by bytes
#'   (C locale), so ISO dates compare correctly. Missing values never pass.
#' @return A basetable containing one row per group.
#' @examples
#' aggregate(mtcars, by = "cyl", value = "mpg", fun = mean)
#' aggregate(mpg ~ cyl, data = mtcars, FUN = mean) # stats::aggregate()
#' @export
aggregate <- function(data, by, value = NULL, fun, ..., na.rm = FALSE, sort = TRUE) {
  if (bt_is_stats_aggregate_call(match.call(expand.dots = FALSE),
                                 if (missing(data)) NULL else data,
                                 if (missing(by)) NULL else by)) {
    return(bt_call_base(sys.call(), quote(stats::aggregate), parent.frame()))
  }
  if (is.character(data) && length(data) == 1L) {
    return(aggregate_from_file(
      data, by = by, value = value,
      fun = if (missing(fun)) "sum" else fun,
      na.rm = if (missing(na.rm)) TRUE else na.rm, sort = sort, ...
    ))
  }
  df <- bt_as_data_frame(data)
  by <- bt_resolve_cols(df, by)

  if (is.null(value)) {
    value <- setdiff(names(df), by)
  } else {
    value <- bt_resolve_cols(df, value)
  }

  if (is.list(fun) || (is.character(fun) && length(fun) > 1L)) {
    return(bt_aggregate_multi(df, by, value, fun, list(...),
                              if (missing(na.rm)) list() else list(na.rm = na.rm), sort))
  }
  native_fun <- bt_aggregate_fun_name(substitute(fun), fun)
  if (!is.null(native_fun) && length(list(...)) == 0L) {
    if (native_fun %in% c("min", "max")) {
      chr <- value[vapply(df[value], is.character, logical(1))]
      if (length(chr)) stop(sprintf(paste(
        "aggregate(): `%s` is character; %s() needs numbers or dates.",
        "If it holds dates, parse it first, e.g. with parsedate()."), chr[1L], native_fun), call. = FALSE)
    }
    out <- bt_engine_aggregate(df, by = by, value = value, fun = native_fun, na.rm = na.rm)
    # min/max of a Date or POSIXct column is a date: restore what the engine drops
    if (native_fun %in% c("min", "max")) for (nm in value) {
      cl <- oldClass(df[[nm]])
      if (!is.null(cl)) out[[nm]] <- structure(out[[nm]], class = cl, tzone = attr(df[[nm]], "tzone"))
    }
    if (sort && length(by) > 0L) {
      out <- bt_engine_order(out, by = by)
    }
    return(out)
  }

  f <- match.fun(fun)
  f_args <- names(formals(args(f)))
  # pass na.rm when fun declares it, or through `...` only when the caller set it,
  # so functions such as paste() do not receive an unrequested na.rm = FALSE
  forward_na_rm <- "na.rm" %in% f_args || (!missing(na.rm) && "..." %in% f_args)

  group_info <- bt_engine_groups(df, by)
  groups <- bt_group_rows(group_info$id)
  keys <- bt_engine_subset(df, rows = group_info$first, cols = by)
  vals <- vector("list", length(groups))
  for (g in seq_along(groups)) {
    idx <- groups[[g]]
    row <- vector("list", length(value))
    names(row) <- value
    for (nm in value) {
      row[[nm]] <- if (forward_na_rm) f(df[[nm]][idx], ..., na.rm = na.rm) else f(df[[nm]][idx], ...)
      if (length(row[[nm]]) != 1L) {
        stop("Aggregate function must return one value per group.", call. = FALSE)
      }
    }
    vals[[g]] <- as.data.frame(row, stringsAsFactors = FALSE)
  }
  vals <- if (length(vals)) do.call(rbind, vals) else
    as.data.frame(stats::setNames(rep(list(numeric()), length(value)), value))
  out <- bt_as_data_table(cbind(bt_as_data_frame(keys), vals))
  if (sort && length(by) > 0L) {
    out <- bt_engine_order(out, by = by)
  }

  out
}

# Several funs: one aggregate() per fun, columns <value>_<fun> in value-major order (as file mode).
bt_aggregate_multi <- function(df, by, value, fun, dots, narm, sort) {
  fun <- as.list(fun)
  nm <- vapply(seq_along(fun), \(i) {
    f <- fun[[i]]
    r <- if (!is.null(names(fun)) && nzchar(names(fun)[i])) names(fun)[i]
      else if (is.character(f)) f else bt_aggregate_fun_name(NULL, f)
    if (is.null(r)) paste0("fun", i) else r
  }, character(1))
  nm[nm == "length"] <- "n"
  parts <- lapply(fun, \(f) bt_as_data_frame(do.call(aggregate, c(
    list(df, by = by, value = value, fun = f), dots, narm, list(sort = sort)))))
  key <- \(p) do.call(paste, c(unname(p[by]), sep = "\r"))
  out <- parts[[1L]][by]
  for (v in value) for (i in seq_along(parts)) {
    p <- parts[[i]]
    out[[paste0(v, "_", nm[i])]] <- if (length(by)) p[[v]][match(key(out), key(p))] else p[[v]]
  }
  bt_as_data_table(out)
}

#' Count rows by group
#'
#' Count rows in a table by one or more grouping columns.
#'
#' @param data A data frame, or a single path to a delimited text file for the
#'   fused one-pass file mode.
#' @param by Character vector of grouping columns.
#' @param sort Whether to sort by descending counts. Ties (groups with the
#'   same count) are broken by ascending group key, so the row order is fully
#'   determined by `by` and `data` -- never by the grouping engine's internal
#'   enumeration order, which is otherwise unspecified.
#' @param name Name of the count column.
#' @param ... In file mode, reader options such as `where`, `delim`.
#' @return A basetable with one row per group.
#' @export
count <- function(data, by, sort = TRUE, name = "n", ...) {
  if (is.character(data) && length(data) == 1L) {
    return(count_from_file(data, by = by, ...))
  }
  out <- bt_engine_count(data, by = by, name = name)
  if (sort) {
    # Ties on `name` are broken by ascending group key, so the row order is
    # fully determined by the data (not by the grouping engine's internal
    # enumeration order, which is otherwise unspecified and can differ across
    # basetable versions).
    key_cols <- setdiff(names(out), name)
    out <- bt_engine_order(
      out, by = c(name, key_cols),
      decreasing = c(TRUE, rep(FALSE, length(key_cols)))
    )
  }
  out
}
