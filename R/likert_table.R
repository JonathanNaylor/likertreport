#' Summarise Likert items in one table
#'
#' Counts the answers to each item and works out the percentage, median and
#' interquartile range. Percentages leave out missing answers, which are shown
#' in their own column.
#'
#' @param data A data frame with one row per respondent.
#' @param items Names of the columns to summarise. All columns by default.
#' @param levels The answer options in order, from most negative to most
#'   positive. They can be words (`"Disagree"`) or numbers (`1:5`), as they
#'   appear in the data. Not needed if the columns are factors that share the
#'   same levels.
#' @param level_names Names to show for the answer options, for example
#'   `c("Disagree", "Neutral", "Agree")` when the data hold 1, 2 and 3.
#' @param labels Full wording of the items, in the same order as `items`.
#' @param digits Decimal places for percentages.
#'
#' @return A data frame of class `likert_table` with one row per item: `item`,
#'   `n`, `missing`, one `n_` and one `pct_` column per answer option, `median`
#'   and `iqr`. The median and interquartile range use the position of each
#'   answer option, so the most negative option is 1. Quartiles use R's
#'   default method (type 7).
#' @seealso [likert_sentences()], [write_likert()], [reverse_items()]
#' @examples
#' agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree",
#'            "Strongly agree")
#' likert_table(study_support, levels = agree)
#' @export
likert_table <- function(data, items = names(data), levels = NULL,
                         level_names = NULL, labels = items, digits = 1) {
  check_items(data, items)
  levels <- find_levels(data, items, levels)
  if (is.null(level_names)) {
    level_names <- levels
  }
  if (length(level_names) != length(levels)) {
    stop("`level_names` must have one name for each of the ",
         length(levels), " answer options.", call. = FALSE)
  }
  if (length(labels) != length(items)) {
    stop("`labels` must have one label for each item.", call. = FALSE)
  }
  codes <- lapply(items, function(i) to_codes(data[[i]], levels, i))
  counts <- t(vapply(codes, function(x) as.numeric(tabulate(x, length(levels))),
                     numeric(length(levels))))
  n <- rowSums(counts)
  percent <- counts / ifelse(n == 0, NA, n) * 100
  out <- data.frame(
    item = as.character(labels),
    n = n,
    missing = vapply(codes, function(x) sum(is.na(x)), numeric(1)),
    stringsAsFactors = FALSE
  )
  for (j in seq_along(levels)) {
    out[[paste0("n_", j)]] <- counts[, j]
    out[[paste0("pct_", j)]] <- percent[, j]
  }
  out$median <- vapply(codes, function(x) {
    if (all(is.na(x))) NA_real_ else as.numeric(stats::median(x, na.rm = TRUE))
  }, numeric(1))
  out$iqr <- vapply(codes, function(x) {
    if (all(is.na(x))) NA_real_ else stats::IQR(x, na.rm = TRUE)
  }, numeric(1))
  structure(out, class = c("likert_table", "data.frame"),
            level_names = as.character(level_names), digits = digits)
}

#' Reverse negatively worded items
#'
#' Turns the answers round, so that agreeing with "I felt lost" counts in the
#' same direction as disagreeing with "I felt supported". Reverse items before
#' adding them into a scale score. For a table of the answers people actually
#' gave, leave them as they are.
#'
#' @inheritParams likert_table
#' @return `data` with the chosen columns reversed.
#' @examples
#' agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree",
#'            "Strongly agree")
#' turned <- reverse_items(study_support, "felt_lost", levels = agree)
#' table(study_support$felt_lost, turned$felt_lost)
#' @export
reverse_items <- function(data, items, levels = NULL) {
  check_items(data, items)
  levels <- find_levels(data, items, levels)
  for (i in items) {
    codes <- to_codes(data[[i]], levels, i)
    turned <- rev(levels)[codes]
    data[[i]] <- if (is.factor(data[[i]])) {
      factor(turned, levels = levels(data[[i]]), ordered = is.ordered(data[[i]]))
    } else {
      same_type(turned, data[[i]])
    }
  }
  data
}

same_type <- function(x, like) {
  if (is.integer(like)) as.integer(x) else if (is.numeric(like)) as.numeric(x) else x
}

check_items <- function(data, items) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  if (length(items) == 0) {
    stop("Choose at least one item.", call. = FALSE)
  }
  absent <- setdiff(items, names(data))
  if (length(absent) > 0) {
    stop("These items are not in the data: ",
         paste(absent, collapse = ", "), ".", call. = FALSE)
  }
}

find_levels <- function(data, items, levels) {
  if (is.null(levels)) {
    found <- lapply(items, function(i) base::levels(data[[i]]))
    if (any(vapply(found, is.null, logical(1))) || length(unique(found)) != 1) {
      stop("Give the answer options in `levels`, from most negative to most ",
           "positive.", call. = FALSE)
    }
    levels <- found[[1]]
  }
  levels <- as.character(levels)
  if (length(levels) < 2 || anyNA(levels) || anyDuplicated(levels)) {
    stop("`levels` needs at least two different answer options.", call. = FALSE)
  }
  levels
}

to_codes <- function(x, levels, name) {
  text <- trimws(as.character(x))
  text[!is.na(text) & text == ""] <- NA
  codes <- match(text, levels)
  unknown <- unique(text[is.na(codes) & !is.na(text)])
  if (length(unknown) > 0) {
    stop("Item \"", name, "\" has answers that are not in `levels`: ",
         paste(utils::head(unknown, 5), collapse = ", "), ".", call. = FALSE)
  }
  codes
}
