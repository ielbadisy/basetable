#' Rolling join two tables
#'
#' Join tables using a rolling match on the last key column.
#' @param x,y Data frames or data tables to join.
#' @param by Character vector of join columns. The last column is treated as the rolling key.
#' @param direction Rolling direction: backward, forward, or nearest. With \code{"nearest"}, a tie between an earlier and a later match of equal distance goes to the one that comes first in \code{y}.
#' @param tolerance Maximum distance allowed for rolling matches.
#' @return A basetable with rows from \code{x} joined to nearest matches in \code{y}:
#'   the columns of \code{x}, then the \code{y} rolling key and the other non-key
#'   columns of \code{y}. A \code{y} column whose name is already in \code{x} gets a
#'   \code{.y} suffix, so the rolling key comes back as e.g. \code{t.y}: the matched
#'   \code{y} time, to check the gap.
#' @examples
#' x <- data.frame(id = 1, t = c(5, 10))
#' y <- data.frame(id = 1, t = c(3, 9), val = c("a", "b"))
#' rollingmerge(x, y, by = c("id", "t")) # t.y is the matched y time
#' @export
rollingmerge <- function(x, y, by, direction = c("backward", "forward", "nearest"), tolerance = Inf) {
  x_dt <- bt_as_data_frame(x)
  y_dt <- bt_as_data_frame(y)
  by <- bt_resolve_cols(x_dt, by)
  bt_resolve_cols(y_dt, by)

  if (length(by) < 1L) {
    stop("`by` must contain at least one column.", call. = FALSE)
  }

  direction <- match.arg(direction)
  roll_key <- by[[length(by)]]
  exact <- setdiff(by, roll_key)

  bt_rolling_join(
    x_dt, y_dt,
    exact = exact,
    x_roll = roll_key,
    y_roll = roll_key,
    direction = direction,
    tolerance = as.numeric(tolerance),
    y_cols = setdiff(names(y_dt), exact)
  )
}
