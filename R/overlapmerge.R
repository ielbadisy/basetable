#' Merge tables on overlapping intervals
#'
#' Join tables by overlapping interval ranges.
#'
#' This is a left join: every row of \code{x} is kept, once per overlapping
#' \code{y} interval, and with \code{NA} in the \code{y} columns when none overlaps.
#' Intervals are closed, so touching endpoints overlap.
#' @param x,y Data frames or data tables to join.
#' @param startx,endx Interval bounds in \code{x}.
#' @param starty,endy Interval bounds in \code{y}.
#' @param by Optional character vector of exact-match grouping columns.
#' @return A basetable with the columns of \code{x} followed by the non-key columns
#'   of \code{y}; a \code{y} column whose name is already in \code{x} gets a \code{.y}
#'   suffix, as in [rollingmerge()].
#' @examples
#' x <- data.frame(id = 1, s = 1, e = 5)
#' y <- data.frame(id = 1, s = c(2, 7), e = c(3, 9))
#' overlapmerge(x, y, "s", "e", "s", "e", by = "id")
#' @export
overlapmerge <- function(x, y, startx, endx, starty, endy, by = NULL) {
  x_dt <- bt_as_data_frame(x)
  y_dt <- bt_as_data_frame(y)

  by <- if (is.null(by)) character(0) else bt_resolve_cols(x_dt, by)
  if (length(by) > 0L) bt_resolve_cols(y_dt, by)
  startx <- bt_resolve_cols(x_dt, startx)
  endx <- bt_resolve_cols(x_dt, endx)
  starty <- bt_resolve_cols(y_dt, starty)
  endy <- bt_resolve_cols(y_dt, endy)

  if (length(startx) != 1L || length(endx) != 1L || length(starty) != 1L || length(endy) != 1L) {
    stop("`startx`, `endx`, `starty`, and `endy` must each name one column.", call. = FALSE)
  }

  y_cols <- setdiff(names(y_dt), by)
  out <- bt_range_join(
    x_dt, y_dt,
    by = by,
    predicates = list(
      list(x = startx, op = "<=", y = endy),
      list(x = endx, op = ">=", y = starty)
    ),
    y_cols = y_cols,
    all.x = TRUE
  )
  bt_suffix_y(out, names(x_dt), y_cols)
}

# Suffix the trailing y columns of a join output that clash with x names.
bt_suffix_y <- function(out, xn, y_cols) {
  i <- length(xn) + which(y_cols %in% xn)
  names(out)[i] <- paste0(names(out)[i], ".y")
  out
}
