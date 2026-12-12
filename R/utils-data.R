#' Separator used in composite group / category names
#' @noRd
.key_sep <- " / "


#' Observed values of a column, in a stable order
#'
#' Factors keep their level order (unused levels dropped);
#' other columns are sorted.
#'
#' @param x A vector without missing values.
#' @return A character vector of observed values.
#' @noRd
.observed_levels <- function(x) {
  if (is.factor(x)) return(levels(droplevels(x)))
  as.character(sort(unique(x), method = "radix"))
}


#' Extract categories (and groups) from a data frame
#'
#' Rows with a missing value in any of the named columns are
#' dropped, and the number dropped is reported in a message.
#' Only observed values (and observed group-category pairs)
#' are returned.
#'
#' @param data A data frame.
#' @param categories A single column name.
#' @param groups An optional single column name.
#' @return A list with `categories` and `groups` (NULL when
#'   groups is NULL): one element per observed category, or
#'   per observed group-category pair, ordered by group then
#'   category.
#' @noRd
.categories_from_data <- function(data, categories, groups = NULL) {
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }
  is_column <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && x %in% names(data)
  }
  if (!is_column(categories)) {
    stop("With data, categories must be the name of one column in data.", call. = FALSE)
  }
  if (!is.null(groups) && !is_column(groups)) {
    stop("With data, groups must be the name of one column in data, or NULL.", call. = FALSE)
  }
  if (identical(categories, groups)) {
    stop("categories and groups must be different columns.", call. = FALSE)
  }

  columns <- c(groups, categories)
  missing_by_column <- vapply(data[columns], function(x) sum(is.na(x)), integer(1))
  keep <- stats::complete.cases(data[columns])
  # NA rows are excluded by design; the count is reported, never silent.
  if (any(!keep)) {
    message(
      "Dropped ", sum(!keep), " of ", nrow(data), " rows with missing values (",
      paste0(names(missing_by_column), ": ", missing_by_column, collapse = ", "), ")."
    )
  }
  if (!any(keep)) stop("No rows remain after dropping missing values.", call. = FALSE)
  data <- data[keep, columns, drop = FALSE]

  category_levels <- .observed_levels(data[[categories]])
  if (is.null(groups)) {
    return(list(categories = category_levels, groups = NULL))
  }

  group_levels <- .observed_levels(data[[groups]])
  pairs <- unique(data.frame(
    group = as.character(data[[groups]]),
    category = as.character(data[[categories]]),
    stringsAsFactors = FALSE
  ))
  pairs <- pairs[order(
    match(pairs$group, group_levels), match(pairs$category, category_levels)
  ), , drop = FALSE]
  list(categories = pairs$category, groups = pairs$group)
}
