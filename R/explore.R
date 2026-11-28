#' Table dimensions
#'
#' Return the number of rows and columns in a table.
#' @param data A data frame or data table.
#' @return A one-row data frame with the row and column counts.
#' @export
dims <- function(data) {
  df <- bt_as_data_frame(data)
  bt_as_data_table(data.frame(rows = nrow(df), cols = ncol(df), stringsAsFactors = FALSE))
}

#' Column types
#'
#' Return the column name, class, and storage type for each variable in a table.
#' @param data A data frame or data table.
#' @return A data frame with one row per column.
#' @export
types <- function(data) {
  df <- bt_as_data_frame(data)
  bt_as_data_table(data.frame(
    column = names(df),
    class = vapply(df, bt_mode, character(1)),
    typeof = vapply(df, typeof, character(1)),
    stringsAsFactors = FALSE
  ))
}

#' Head and tail rows
#'
#' Return the first and last `n` rows of a table.
#' @param data A data frame or data table.
#' @param n Number of rows to show from the start and end.
#' @return A basetable containing the selected rows.
#' @export
headtail <- function(data, n = 3) {
  df <- bt_as_data_frame(data)
  if (nrow(df) <= (2L * n)) {
    return(bt_as_data_table(df))
  }
  idx <- c(seq_len(n), seq.int(nrow(df) - n + 1L, nrow(df)))
  bt_as_data_table(df[idx, , drop = FALSE])
}

#' Compact table preview
#'
#' Print a concise preview of a table with its row and column counts and a short
#' summary of each variable.
#' @param data A data frame or data table.
#' @param width Maximum line width for printed output.
#' @return The input data, invisibly.
#' @export
preview <- function(data, width = getOption("width")) {
  df <- bt_as_data_frame(data)
  cat(sprintf("Rows: %s  Columns: %s\n", nrow(df), ncol(df)))
  for (nm in names(df)) {
    vals <- paste(utils::head(as.character(df[[nm]]), 3L), collapse = ", ")
    line <- sprintf("$ %s <%s> %s", nm, bt_mode(df[[nm]]), vals)
    cat(substr(line, 1L, width), "\n", sep = "")
  }
  invisible(data)
}

#' Column descriptions
#'
#' Summarize a table with basic counts, missingness, distinct values, and
#' descriptive statistics.
#' @param data A data frame or data table.
#' @param cols Optional character vector of columns to describe.
#' @param top_n Number of most frequent values to show for non-numeric columns.
#' @return A basetable with one row per column. `distinct` counts non-missing
#'   values only; missing values are counted in `missing`.
#' @export
describe <- function(data, cols = NULL, top_n = 3) {
  df <- bt_as_data_frame(data)
  if (!is.null(cols)) {
    cols <- bt_resolve_cols(df, cols)
    df <- df[, cols, drop = FALSE]
  }

  rows <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    is_num <- is.numeric(x)
    qs <- if (is_num) stats::quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE) else rep(NA_real_, 3L)

    data.frame(
      column = nm,
      class = bt_mode(x),
      n = length(x),
      missing = sum(is.na(x)),
      missing_prop = mean(is.na(x)),
      distinct = bt_distinct_n(x[!is.na(x)]),
      mean = if (is_num) mean(x, na.rm = TRUE) else NA_real_,
      sd = if (is_num) stats::sd(x, na.rm = TRUE) else NA_real_,
      min = if (is_num) suppressWarnings(min(x, na.rm = TRUE)) else NA_real_,
      q25 = qs[[1L]],
      median = qs[[2L]],
      q75 = qs[[3L]],
      max = if (is_num) suppressWarnings(max(x, na.rm = TRUE)) else NA_real_,
      top = if (!is_num) bt_top_values(x, n = top_n) else "",
      stringsAsFactors = FALSE
    )
  })

  bt_as_data_table(do.call(rbind, rows))
}

#' Compact variable profile
#'
#' Return a compact profile table for the variables in a data set.
#' @param data A data frame or data table.
#' @param cols Optional character vector of columns to profile.
#' @param top_n Number of most frequent values to show for non-numeric columns.
#' @param ... Arguments of [stats::profile()] only.
#' @details basetable's `profile()` masks [stats::profile()] when attached; a
#'   fitted model (any non-data-frame `data`) goes to [stats::profile()].
#' @return A basetable with one row per column.
#' @export
profile <- function(data, cols = NULL, top_n = 3, ...) {
  if (...length() > 0L || "fitted" %in% names(sys.call()) || !is.data.frame(data)) {
    return(bt_call_base(sys.call(), quote(stats::profile), parent.frame(), c(data = "fitted")))
  }
  describe(data, cols = cols, top_n = top_n)
}

#' Frequency table
#'
#' Count the occurrences of values in a column, optionally within groups.
#' @param data A data frame, or a single path to a delimited text file. In file mode the second argument is taken as the grouping column(s).
#' @param column Name of the column to tabulate.
#' @param by Optional grouping column or columns.
#' @param prop Whether to include proportions.
#' @param sort Whether to sort rows by descending frequency.
#' @param ... In file mode, reader options such as \code{where}, \code{delim}.
#' @param na.rm If \code{TRUE}, rows with a missing \code{column} are dropped
#'   before counting, so they are not in the proportion denominators. If
#'   \code{FALSE} (default) they are counted, and their rows come last.
#' @return A basetable containing frequencies, and proportions when requested.
#' @export
freq <- function(data, column, by = NULL, prop = FALSE, sort = TRUE, ..., na.rm = FALSE) {
  if (is.character(data) && length(data) == 1L) {
    groups <- if (!missing(column)) column else by
    return(freq_from_file(data, by = groups, sort = sort, ...))
  }
  df <- bt_as_data_frame(data)
  column <- bt_resolve_cols(df, column)
  if (length(column) != 1L) {
    stop("`column` must name exactly one column.", call. = FALSE)
  }

  by <- if (is.null(by)) character(0) else bt_resolve_cols(df, by)
  groups <- c(by, column)
  if (na.rm) df <- df[!is.na(df[[column]]), , drop = FALSE]
  out <- count(df, by = groups, sort = FALSE)

  if (prop) {
    if (length(by) == 0L) {
      out[["prop"]] <- out[["n"]] / sum(out[["n"]])
    } else {
      group_info <- bt_engine_groups(out, by)
      group_rows <- bt_group_rows(group_info$id)
      out[["prop"]] <- NA_real_
      for (idx in group_rows) {
        out[["prop"]][idx] <- out[["n"]][idx] / sum(out[["n"]][idx])
      }
    }
  }

  if (sort) {
    out <- bt_engine_order(out, by = "n", decreasing = TRUE)
  }

  bt_na_last(out, column)
}

# Move rows with a missing value in `cols` to the end, keeping the order otherwise.
bt_na_last <- function(data, cols) {
  df <- bt_as_data_frame(data)
  bt_as_data_table(df[order(!stats::complete.cases(df[cols]), method = "radix"), , drop = FALSE])
}

#' Table 1-style descriptive summary
#'
#' Build a publication-style summary table of one or more variables, optionally
#' stratified by a grouping column, in the manner of a clinical "Table 1".
#'
#' @param data A data.frame.
#' @param vars Character vector of variables to summarize. Defaults to every
#'   column other than `by`.
#' @param by Optional single column name used to stratify the summary.
#' @param overall Include an "Overall" column alongside the by-group columns.
#' @param p_value Include a column of between-group p-values. Requires `by`.
#' @param digits Number of decimal places used when formatting numbers.
#' @param stat Summary statistics shown for numeric variables, one row each,
#'   in the order given. Any of `"meansd"` (mean and standard deviation),
#'   `"medianiqr"` (median with first and third quartiles, from
#'   [stats::quantile()] with its default `type = 7`) and `"minmax"`
#'   (minimum and maximum). Missing values are ignored. Defaults to
#'   `"meansd"`.
#'
#' @details The p-value for a numeric variable is always a Welch t-test (two
#'   groups) or a Welch one-way ANOVA (more groups), whatever `stat` is. It is
#'   shown on the first statistic row.
#'
#' @return A basetable with one row per variable (or variable level), and one
#'   column per stratum plus `Overall`/`p_value` as requested.
#' @examples
#' summarytab(mtcars, vars = c("mpg", "cyl"), by = "am")
#' summarytab(mtcars, vars = "mpg", by = "am", stat = c("medianiqr", "minmax"))
#' @export
summarytab <- function(data, vars = NULL, by = NULL, overall = TRUE, p_value = FALSE, digits = 1,
                       stat = "meansd") {
  df <- bt_as_data_frame(data)
  stat_choices <- c("meansd", "medianiqr", "minmax")
  if (!is.character(stat) || length(stat) == 0L || anyNA(stat) || !all(stat %in% stat_choices)) {
    stop("`stat` must contain only \"meansd\", \"medianiqr\" or \"minmax\".", call. = FALSE)
  }
  stat <- unique(stat)

  if (!is.null(by)) {
    by <- bt_resolve_cols(df, by)
    if (length(by) != 1L) {
      stop("`by` must name exactly one column.", call. = FALSE)
    }
  }

  if (is.null(vars)) {
    vars <- setdiff(names(df), by)
  } else {
    vars <- bt_resolve_cols(df, vars)
  }

  if (!is.null(by) && any(vars %in% by)) {
    stop("`vars` must not include the stratification column.", call. = FALSE)
  }
  if (length(vars) == 0L) {
    stop("`vars` must contain at least one column.", call. = FALSE)
  }
  if (p_value && is.null(by)) {
    stop("`p_value = TRUE` requires `by`.", call. = FALSE)
  }
  if (is.null(by) && !overall) {
    stop("`overall` must be TRUE when `by` is NULL.", call. = FALSE)
  }

  group <- if (is.null(by)) NULL else df[[by]]
  group_keys <- if (is.null(group)) character(0) else bt_summarytab_keys(group, sort = is.numeric(group))
  group_labels <- vapply(group_keys, bt_summarytab_label, character(1))

  rows <- vector("list", length = 0L)

  for (var in vars) {
    x <- df[[var]]
    p_value_label <- if (p_value) bt_summarytab_p_value(x, group) else NULL

    if (is.numeric(x)) {
      for (j in seq_along(stat)) {
        group_values <- if (length(group_keys) > 0L) {
          vapply(group_keys, function(key) {
            bt_summarytab_numeric(x[bt_summarytab_match(group, key)], digits = digits, stat = stat[[j]])
          }, character(1))
        } else {
          character(0)
        }

        rows[[length(rows) + 1L]] <- bt_summarytab_row(
          variable = if (j == 1L) var else "",
          level = bt_summarytab_stat_label(stat[[j]]),
          group_labels = group_labels,
          group_values = group_values,
          overall = overall,
          overall_value = bt_summarytab_numeric(x, digits = digits, stat = stat[[j]]),
          p_value = p_value,
          p_value_label = if (j == 1L) p_value_label else ""
        )
      }

      if (any(is.na(x))) {
        missing_values <- if (length(group_keys) > 0L) {
          vapply(group_keys, function(key) {
            mask <- bt_summarytab_match(group, key)
            bt_summarytab_count_pct(sum(is.na(x[mask])), sum(mask), digits = digits)
          }, character(1))
        } else {
          character(0)
        }

        rows[[length(rows) + 1L]] <- bt_summarytab_row(
          variable = "",
          level = "Missing",
          group_labels = group_labels,
          group_values = missing_values,
          overall = overall,
          overall_value = bt_summarytab_count_pct(sum(is.na(x)), length(x), digits = digits),
          p_value = p_value,
          p_value_label = ""
        )
      }

      next
    }

    level_keys <- bt_summarytab_keys(x)
    for (i in seq_along(level_keys)) {
      level_key <- level_keys[[i]]
      level_mask <- bt_summarytab_match(x, level_key)
      group_values <- if (length(group_keys) > 0L) {
        vapply(group_keys, function(key) {
          mask <- bt_summarytab_match(group, key)
          bt_summarytab_count_pct(sum(level_mask & mask, na.rm = TRUE), sum(mask), digits = digits)
        }, character(1))
      } else {
        character(0)
      }

      rows[[length(rows) + 1L]] <- bt_summarytab_row(
        variable = if (i == 1L) var else "",
        level = bt_summarytab_label(level_key),
        group_labels = group_labels,
        group_values = group_values,
        overall = overall,
        overall_value = bt_summarytab_count_pct(sum(level_mask, na.rm = TRUE), length(x), digits = digits),
        p_value = p_value,
        p_value_label = if (i == 1L) p_value_label else ""
      )
    }
  }

  bt_as_data_table(do.call(rbind, rows))
}

#' Compare tables
#'
#' Compare dimensions, names, types, missingness, and key overlap for two
#' tables.
#' @param x,y Data frames or data tables to compare.
#' @param by Optional key columns for overlap checks.
#' @return A list of comparison tables.
#' @export
compare <- function(x, y, by = NULL) {
  x_df <- bt_as_data_frame(x)
  y_df <- bt_as_data_frame(y)

  out <- list(
    dims = data.frame(
      object = c("x", "y"),
      rows = c(nrow(x_df), nrow(y_df)),
      cols = c(ncol(x_df), ncol(y_df)),
      stringsAsFactors = FALSE
    ),
    names = data.frame(
      column = union(names(x_df), names(y_df)),
      in_x = union(names(x_df), names(y_df)) %in% names(x_df),
      in_y = union(names(x_df), names(y_df)) %in% names(y_df),
      stringsAsFactors = FALSE
    ),
    types = merge(types(x_df), types(y_df), by = "column", all = TRUE, suffixes = c(".x", ".y")),
    missing = merge(
      missingness(x_df, margin = "column"),
      missingness(y_df, margin = "column"),
      by = "column",
      all = TRUE,
      suffixes = c(".x", ".y")
    )
  )

  if (!is.null(by)) {
    by <- bt_resolve_cols(x_df, by)
    bt_resolve_cols(y_df, by)
    x_keys <- unique(x_df[, by, drop = FALSE])
    y_keys <- unique(y_df[, by, drop = FALSE])
    out$key_overlap <- data.frame(
      x_unique = nrow(x_keys),
      y_unique = nrow(y_keys),
      common = nrow(bt_join_rows(x_keys, y_keys, by = by)),
      stringsAsFactors = FALSE
    )
  }

  lapply(out, function(x) {
    if (inherits(x, "data.frame")) bt_as_data_table(x) else x
  })
}

bt_summarytab_row <- function(variable, level, group_labels, group_values, overall, overall_value, p_value, p_value_label) {
  out <- list(variable = variable, level = level)

  if (length(group_labels) > 0L) {
    for (i in seq_along(group_labels)) {
      out[[group_labels[[i]]]] <- group_values[[i]]
    }
  }

  if (overall) {
    out$Overall <- overall_value
  }
  if (p_value) {
    out$p_value <- p_value_label
  }

  bt_as_data_table(as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE))
}

bt_summarytab_numeric <- function(x, digits = 1, stat = "meansd") {
  x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return("NA")
  }
  fmt <- function(v) bt_summarytab_number(v, digits = digits)

  switch(stat,
    meansd = paste0(fmt(mean(x)), " (", fmt(stats::sd(x)), ")"),
    medianiqr = {
      q <- stats::quantile(x, probs = c(0.5, 0.25, 0.75), names = FALSE)
      paste0(fmt(q[[1L]]), " [", fmt(q[[2L]]), ", ", fmt(q[[3L]]), "]")
    },
    minmax = paste0(fmt(min(x)), ", ", fmt(max(x)))
  )
}

bt_summarytab_stat_label <- function(stat) {
  switch(stat,
    meansd = "Mean (SD)",
    medianiqr = "Median [Q1, Q3]",
    minmax = "Min, Max"
  )
}

bt_summarytab_count_pct <- function(n, total, digits = 1) {
  if (total == 0L) {
    return("NA")
  }

  paste0(
    n,
    " (",
    bt_summarytab_number(100 * (n / total), digits = digits),
    "%)"
  )
}

bt_summarytab_number <- function(x, digits = 1) {
  if (is.na(x)) {
    return("NA")
  }

  # round first and add 0 so values that round to zero print "0.0", not "-0.0"
  formatC(round(x, digits) + 0, digits = digits, format = "f")
}

bt_summarytab_keys <- function(x, sort = FALSE) {
  x_chr <- as.character(if (sort) sort(x) else x)
  observed <- unique(x_chr[!is.na(x_chr)])

  if (is.factor(x)) {
    observed <- levels(x)[levels(x) %in% observed]
  }

  if (any(is.na(x))) {
    c(observed, "<NA>")
  } else {
    observed
  }
}

bt_summarytab_label <- function(key) {
  if (identical(key, "<NA>")) "Missing" else key
}

bt_summarytab_match <- function(x, key) {
  if (identical(key, "<NA>")) {
    is.na(x)
  } else {
    !is.na(x) & as.character(x) == key
  }
}

bt_summarytab_p_value <- function(x, group) {
  keep <- !is.na(group)
  x <- x[keep]
  group <- group[keep]

  if (length(group) == 0L || length(unique(group)) < 2L) {
    return(NA_character_)
  }

  p <- tryCatch({
    if (is.numeric(x)) {
      keep_x <- !is.na(x)
      x <- x[keep_x]
      group <- droplevels(as.factor(group[keep_x]))

      if (length(x) == 0L || length(unique(group)) < 2L) {
        NA_real_
      } else if (nlevels(group) == 2L) {
        stats::t.test(x ~ group)$p.value
      } else {
        stats::oneway.test(x ~ group)$p.value
      }
    } else {
      # missing values are reported as a row but are not a category of the test
      tbl <- table(as.character(x), group)

      if (nrow(tbl) < 2L || ncol(tbl) < 2L) {
        NA_real_
      } else {
        suppressWarnings(stats::chisq.test(tbl)$p.value)
      }
    }
  }, error = function(e) {
    if (!is.numeric(x)) {
      tbl <- table(as.character(x), group)
      if (all(dim(tbl) == c(2L, 2L))) {
        return(stats::fisher.test(tbl)$p.value)
      }
    }
    NA_real_
  })

  if (is.na(p)) {
    return(NA_character_)
  }

  format.pval(p, digits = 3, eps = 0.001)
}
