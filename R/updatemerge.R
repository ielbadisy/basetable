#' Update rows from another table
#'
#' Update matching rows in \code{x} from \code{y}.
#' @param x,y Data frames or data tables.
#' @param by Character vector of key columns. Keys must be unique in \code{y}.
#' @param cols Optional columns to update.
#' @param na.rm If \code{TRUE} (the default), a missing value in \code{y} leaves the
#'   value in \code{x} unchanged; if \code{FALSE}, it overwrites it.
#' @param na_matches How missing key values match: \code{"na"} (the default) lets
#'   \code{NA} match \code{NA}, \code{"never"} leaves rows with a missing key untouched.
#' @return A basetable with selected columns updated from \code{y}.
#' @examples
#' x <- data.frame(id = 1:3, v = c(1, 2, 3))
#' y <- data.frame(id = c(1, 2), v = c(10, NA))
#' updatemerge(x, y, by = "id")                # NA in y keeps x's value
#' updatemerge(x, y, by = "id", na.rm = FALSE) # NA in y overwrites
#' @export
updatemerge <- function(x, y, by, cols = NULL, na.rm = TRUE, na_matches = c("na", "never")) {
  na_matches <- match.arg(na_matches)
  x_dt <- bt_as_data_frame(x)
  y_dt <- bt_as_data_frame(y)
  by <- bt_resolve_cols(x_dt, by)
  bt_resolve_cols(y_dt, by)
  if (anyDuplicated(y_dt[by])) {
    stop("`y` has duplicated keys (", paste(by, collapse = ", "),
         "); each key must appear once to update `x`.", call. = FALSE)
  }

  if (is.null(cols)) {
    cols <- setdiff(intersect(names(x_dt), names(y_dt)), by)
  }
  cols <- bt_resolve_cols(x_dt, cols)

  if (na_matches == "never") y_dt <- y_dt[!bt_na_key(y_dt, by), , drop = FALSE]
  idx <- bt_first_match(x_dt, y_dt, by)

  for (nm in cols) {
    values <- y_dt[[nm]][idx]
    keep <- !is.na(idx)
    if (na.rm) keep <- keep & !is.na(values)
    x_dt[[nm]][keep] <- values[keep]
  }

  bt_as_data_table(x_dt)
}
