#' Merge two tables
#'
#' Merge two tables using shared keys.
#' @param x,y Data frames or data tables to merge.
#' @param by Optional character vector of join columns.
#' @param all,all.x,all.y Controls for keeping unmatched rows.
#' @param sort Whether to sort the result.
#' @param suffixes Suffixes used for overlapping column names.
#' @param ... Arguments of [base::merge()] only (`by.x`, `by.y`,
#'   `incomparables`, `no.dups`, ...). `by.x` and `by.y` alone (as character
#'   vectors) stay on the basetable path; any other base argument sends the
#'   whole call to [base::merge()] and its result is returned.
#' @param na_matches How missing key values match. `"na"` (the default, as in
#'   [base::merge()]) lets `NA` match `NA`; `"never"` makes a row with any
#'   missing key match nothing (it is still kept by `all.x`/`all.y`).
#' @details basetable's `merge()` masks [base::merge()] when the package is
#'   attached. Calls that use only the arguments above keep basetable's
#'   behaviour (`sort = FALSE` by default, a basetable result). With `by.x`
#'   and `by.y`, the key columns take the names used in `x`. Calls with other
#'   base-only arguments go to [base::merge()], so base code keeps working.
#'
#'   With no common column and no `by`, `merge()` errors; use [crossmerge()]
#'   for a Cartesian product. Key columns must have compatible types (numbers
#'   with numbers, text or factors with text or factors).
#' @return A basetable containing the merged rows.
#' @examples
#' a <- data.frame(id = 1:3, u = c("x", "y", "z"))
#' b <- data.frame(id = c(2, 3, 4), v = c(10, 20, 30))
#' merge(a, b, by = "id")
#' merge(a, b, by.x = "id", by.y = "id", all = TRUE)
#' merge(a, b, by = "id", no.dups = TRUE) # base::merge()
#' d <- data.frame(id = c(1, NA), w = 1:2)
#' merge(d, d, by = "id")                       # NA matches NA, as in base
#' merge(d, d, by = "id", na_matches = "never") # NA keys never match
#' @export
merge <- function(x,
                  y,
                  by = NULL,
                  all = FALSE,
                  all.x = all,
                  all.y = all,
                  sort = FALSE,
                  suffixes = c(".x", ".y"),
                  ...,
                  na_matches = c("na", "never")) {
  na_matches <- match.arg(na_matches)
  x_dt <- bt_as_data_frame(x)
  y_dt <- bt_as_data_frame(y)
  if (...length() > 0L) {
    byxy <- setequal(names(match.call(expand.dots = FALSE)$...), c("by.x", "by.y")) &&
      bt_merge_byxy(x_dt, y_dt, ...)
    if (!byxy) return(bt_call_base(sys.call(), quote(base::merge), parent.frame()))
    by <- list(...)$by.x
    names(y_dt)[match(list(...)$by.y, names(y_dt))] <- by
  }

  if (is.null(by)) {
    by <- commonnames(x_dt, y_dt)
  }
  if (length(by) == 0L) {
    stop("No common join columns found; supply `by`, or use crossmerge() for a Cartesian product.",
         call. = FALSE)
  }
  by <- bt_resolve_cols(x_dt, by)
  bt_resolve_cols(y_dt, by)
  bad <- by[vapply(by, \(k) bt_key_kind(x_dt[[k]]) != bt_key_kind(y_dt[[k]]), logical(1))]
  if (length(bad)) {
    stop("Join key types differ: ", paste(vapply(bad, \(k) sprintf(
      "`%s` is %s in x but %s in y", k, class(x_dt[[k]])[1L], class(y_dt[[k]])[1L]), ""),
      collapse = "; "), ". Convert one side first.")
  }

  y_na <- NULL
  if (na_matches == "never") {
    # A row with a missing key cannot match: drop it from the join, keep it
    # only when its side is kept (unmatched y rows are appended at the end).
    if (!isTRUE(all.x)) x_dt <- x_dt[!bt_na_key(x_dt, by), , drop = FALSE]
    ny <- bt_na_key(y_dt, by)
    if (isTRUE(all.y) && any(ny)) y_na <- y_dt[ny, , drop = FALSE]
    y_dt <- y_dt[!ny, , drop = FALSE]
  }
  out <- bt_join_rows(x_dt, y_dt, by = by, all.x = all.x, all.y = all.y, suffixes = suffixes)
  if (!is.null(y_na)) {
    out <- bt_as_data_table(rbind(bt_as_data_frame(out), bt_as_data_frame(
      bt_join_rows(x_dt[0L, , drop = FALSE], y_na, by = by, all.y = TRUE, suffixes = suffixes))))
  }
  # Factor keys match by label; like base::merge(), keep the key a factor
  # with x's levels, adding y's new levels only when y rows are kept.
  for (k in by) {
    if (is.factor(x_dt[[k]]) && is.factor(y_dt[[k]]) && !is.factor(out[[k]])) {
      lev <- levels(x_dt[[k]])
      if (isTRUE(all.y)) lev <- union(lev, levels(y_dt[[k]]))
      out[[k]] <- factor(out[[k]], levels = lev)
    }
  }
  if (sort) out <- bt_engine_order(out, by = by)

  out
}

# TRUE when by.x/by.y can run on the engine: character keys of equal length,
# and no non-key y column already carrying an x key name.
bt_merge_byxy <- function(x, y, by.x, by.y) {
  is.character(by.x) && is.character(by.y) && length(by.x) == length(by.y) &&
    all(by.x %in% names(x)) && all(by.y %in% names(y)) &&
    !any(by.x %in% setdiff(names(y), by.y))
}

# Key compatibility classes, mirroring the native join: numbers match
# numbers, text matches text or factors, anything else needs the same type.
bt_key_kind <- function(v) {
  t <- typeof(v)
  if (is.factor(v) || t == "character") "text" else if (t %in% c("logical", "integer", "double")) "number" else t
}

bt_na_key <- function(d, by) rowSums(is.na(d[by])) > 0L
