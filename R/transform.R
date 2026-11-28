#' @rdname subset
#' @export
transform <- function(data, ..., .keep = TRUE, by = NULL) {
  dots <- as.list(substitute(list(...)))[-1L]
  nm <- names(sys.call())
  # a new column `d`, `da` or `dat` partially matches `data`: take it back as a column
  if (!"data" %in% nm && any(nzchar(nm) & startsWith("data", nm))) {
    args <- as.list(sys.call())[-1L]
    args <- args[!names(args) %in% c(".keep", "by")]
    i <- match("", names(args))
    data <- eval(args[[i]], parent.frame())
    dots <- args[-i]
  }
  bt_transform(data, dots, env = parent.frame(), keep = .keep, by = by)
}

bt_transform <- function(data, dots, env, keep = TRUE, by = NULL) {
  df <- bt_as_data_frame(data)

  if (length(dots) == 0L) {
    return(bt_as_data_table(df))
  }

  nms <- names(dots)
  if (is.null(nms) || any(nms == "")) {
    stop("All transformation expressions must be named.", call. = FALSE)
  }

  created <- character()
  if (is.null(by)) {
    for (i in seq_along(dots)) {
      nm <- nms[[i]]
      value <- eval(dots[[i]], envir = bt_data_mask(df, env), enclos = env)
      df[[nm]] <- bt_set_row_names(value, nrow(df))
      created <- c(created, nm)
    }
  } else {
    by_cols <- bt_resolve_cols(df, by)
    groups <- bt_group_rows(bt_engine_groups(df, by_cols)$id)
    for (i in seq_along(dots)) {
      nm <- nms[[i]]
      out <- vector("list", length(groups))
      for (g in seq_along(groups)) {
        idx <- groups[[g]]
        mask <- bt_data_mask(df[idx, , drop = FALSE], env)
        value <- eval(dots[[i]], envir = mask, enclos = env)
        out[[g]] <- bt_set_row_names(value, length(idx))
      }
      # c() keeps the class (Date, POSIXct, factor) of the per-group results
      df[[nm]] <- do.call(c, unname(out))[order(unlist(groups))]
      created <- c(created, nm)
    }
  }

  if (!isTRUE(keep)) {
    df <- df[, unique(created), drop = FALSE]
  }

  bt_as_data_table(df)
}

#' Modify a table within an environment
#'
#' Evaluate expressions inside a table and return the modified result.
#' @param data A data frame or data table.
#' @param expr An expression evaluated in the data's environment.
#' @param ... Arguments of [base::within()] only.
#' @details basetable's `within()` masks [base::within()] when attached; a
#'   list or any non-data-frame `data`, or extra arguments, go to [base::within()].
#' @return A basetable containing the modified table.
#' @export
within <- function(data, expr, ...) {
  if (...length() > 0L || !is.data.frame(data)) {
    return(bt_call_base(sys.call(), quote(base::within), parent.frame()))
  }
  df <- bt_as_data_frame(data)
  # unhashed env: as.list() then returns new variables in the order base::within() uses
  env <- list2env(as.list(df), envir = new.env(hash = FALSE, parent = parent.frame()))
  eval(substitute(expr), envir = env)
  out <- as.list.environment(env, all.names = TRUE)
  out <- out[!vapply(out, is.null, logical(1))]
  new <- setdiff(names(out), names(df))
  # new objects that are not one value per row are temporaries, not columns
  new <- new[vapply(out[new], \(x) length(x) == nrow(df), logical(1))]
  df <- df[intersect(names(df), names(out))]
  df[new] <- out[new]
  for (nm in setdiff(names(df), new)) df[[nm]] <- out[[nm]]
  bt_as_data_table(df)
}
