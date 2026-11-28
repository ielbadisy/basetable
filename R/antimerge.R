#' Anti-join two tables
#'
#' Keep rows in \code{x} whose keys do not exist in \code{y}.
#' @param x,y Data frames or data tables to compare.
#' @param by Character vector of join columns.
#' @param na_matches How missing key values match, as in [merge()]: `"na"` (the
#'   default) lets `NA` match `NA`; `"never"` makes a row of \code{x} with any
#'   missing key match nothing.
#' @return A basetable containing rows from \code{x} without matches in \code{y}.
#' @export
antimerge <- function(x, y, by, na_matches = c("na", "never")) {
  na_matches <- match.arg(na_matches)
  x_df <- bt_as_data_frame(x)
  y_df <- bt_as_data_frame(y)
  by <- bt_resolve_cols(x_df, by)
  bt_resolve_cols(y_df, by)

  if (length(by) < 1L) {
    stop("`by` must contain at least one column.", call. = FALSE)
  }

  m <- bt_engine_match_mask(x_df, y_df, by)
  if (na_matches == "never") m[bt_na_key(x_df, by)] <- FALSE
  bt_engine_subset(x_df, rows = !m)
}
