#' Write results sentences for Likert items
#'
#' Gives one sentence per item that can be edited and placed in a results
#' chapter. The two halves of the scale are added together: with five options,
#' the top two are the positive answers and the bottom two the negative ones.
#'
#' @param x A table made by [likert_table()].
#' @param side `"larger"` reports whichever side more people chose,
#'   `"positive"` or `"negative"` always reports that side.
#' @return A character vector with one sentence per item.
#' @examples
#' agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree",
#'            "Strongly agree")
#' result <- likert_table(study_support, levels = agree)
#' likert_sentences(result)
#' @export
likert_sentences <- function(x, side = c("larger", "positive", "negative")) {
  check_table(x)
  side <- match.arg(side)
  names <- attr(x, "level_names")
  k <- length(names)
  half <- k %/% 2
  vapply(seq_len(nrow(x)), function(i) {
    label <- x$item[i]
    if (x$n[i] == 0) {
      return(paste0("No respondents answered \"", label, "\"."))
    }
    counts <- unlist(x[i, paste0("n_", seq_len(k))], use.names = FALSE)
    low <- sum(counts[seq_len(half)])
    high <- sum(counts[seq(k - half + 1, k)])
    tie <- side == "larger" && low == high
    use_high <- side == "positive" || (side == "larger" && high >= low)
    chosen <- if (use_high) seq(k, k - half + 1) else seq_len(half)
    total <- if (use_high) high else low
    text <- paste0(
      total, " of the ", x$n[i], " respondents who answered (",
      show_percent(total / x$n[i] * 100, attr(x, "digits")), ") chose ",
      join_or(paste0("\"", names[chosen], "\"")), " for \"", label, "\""
    )
    if (tie) {
      text <- paste0(text, ", and the same number chose ",
                     join_or(paste0("\"", names[seq_len(half)], "\"")))
    }
    text <- paste0(text, " (median = ", format(x$median[i]),
                   ", IQR = ", format(x$iqr[i]), ").")
    if (x$missing[i] > 0) {
      text <- paste0(text, " ", x$missing[i],
                     if (x$missing[i] == 1) " answer was" else " answers were",
                     " missing.")
    }
    text
  }, character(1))
}

#' Save a Likert table
#'
#' The file type follows the file name. `.html` and `.doc` files open in
#' 'Microsoft Word' as an editable table, `.md` is a Markdown table and `.csv`
#' opens in a spreadsheet.
#'
#' @param x A table made by [likert_table()].
#' @param file File name ending in `.doc`, `.html`, `.md` or `.csv`.
#' @param title Table title. Not used in `.csv` files.
#' @return The file name, invisibly.
#' @examples
#' agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree",
#'            "Strongly agree")
#' result <- likert_table(study_support, levels = agree)
#' file <- tempfile(fileext = ".doc")
#' write_likert(result, file, title = "Table 1. Views on study support")
#' @export
write_likert <- function(x, file, title = NULL) {
  check_table(x)
  type <- tolower(sub(".*\\.", "", basename(file)))
  cells <- as.data.frame(format(x), stringsAsFactors = FALSE)
  lines <- switch(
    type,
    html = , htm = , doc = html_lines(x, cells, title),
    md = markdown_lines(cells, title),
    csv = NULL,
    stop("`file` must end in .doc, .html, .md or .csv.", call. = FALSE)
  )
  if (type == "csv") {
    utils::write.csv(cells, file, row.names = FALSE, fileEncoding = "UTF-8")
  } else {
    con <- file(file, open = "wb")
    on.exit(close(con))
    writeLines(enc2utf8(lines), con, useBytes = TRUE)
  }
  invisible(file)
}

#' @export
format.likert_table <- function(x, ...) {
  names <- attr(x, "level_names")
  digits <- attr(x, "digits")
  out <- data.frame(Item = x$item, n = as.character(x$n),
                    stringsAsFactors = FALSE)
  for (j in seq_along(names)) {
    out[[names[j]]] <- ifelse(
      x$n == 0, "-",
      paste0(x[[paste0("n_", j)]], " (",
             show_percent(x[[paste0("pct_", j)]], digits), ")")
    )
  }
  out$Median <- ifelse(is.na(x$median), "-", as.character(x$median))
  out$IQR <- ifelse(is.na(x$iqr), "-", as.character(x$iqr))
  out$Missing <- as.character(x$missing)
  out
}

#' @export
print.likert_table <- function(x, ...) {
  print(format(x), row.names = FALSE, right = FALSE)
  invisible(x)
}

#' @export
`[.likert_table` <- function(x, i, j, ...) {
  out <- NextMethod()
  if (is.data.frame(out) && !identical(names(out), names(x))) {
    class(out) <- "data.frame"
  } else if (is.data.frame(out)) {
    attr(out, "level_names") <- attr(x, "level_names")
    attr(out, "digits") <- attr(x, "digits")
  }
  out
}

check_table <- function(x) {
  if (!inherits(x, "likert_table")) {
    stop("`x` must be a table made by likert_table().", call. = FALSE)
  }
}

# Rounds halves up, as people expect in a report (base R rounds 12.5 to 12).
show_percent <- function(x, digits) {
  scale <- 10^digits
  ifelse(is.na(x), "-",
         paste0(formatC(floor(x * scale + 0.5 + 1e-9) / scale,
                        format = "f", digits = digits), "%"))
}

join_or <- function(x) {
  if (length(x) == 1) {
    return(x)
  }
  paste(paste(x[-length(x)], collapse = ", "), "or", x[length(x)])
}

markdown_lines <- function(cells, title) {
  safe <- function(x) gsub("|", "\\|", gsub("[\r\n]+", " ", x), fixed = TRUE)
  row <- function(x) paste0("| ", paste(safe(x), collapse = " | "), " |")
  align <- c(":---", rep("---:", ncol(cells) - 1))
  c(if (!is.null(title)) c(title, ""),
    row(names(cells)),
    paste0("| ", paste(align, collapse = " | "), " |"),
    apply(cells, 1, row))
}

html_lines <- function(x, cells, title) {
  safe <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  row <- function(values, tag, border) {
    align <- c("left", rep("center", length(values) - 1))
    paste0("<tr>", paste0("<", tag, " style=\"text-align:", align,
                          ";padding:4px 8px;", border, "\">", safe(values),
                          "</", tag, ">", collapse = ""), "</tr>")
  }
  line <- "1px solid black"
  body <- vapply(seq_len(nrow(cells)), function(i) {
    row(unlist(cells[i, ], use.names = FALSE), "td",
        if (i == nrow(cells)) paste0("border-bottom:", line, ";") else "")
  }, character(1))
  c("<!DOCTYPE html>", "<html lang=\"en\">", "<head>",
    "<meta charset=\"utf-8\">",
    paste0("<title>", safe(if (is.null(title)) "Likert table" else title),
           "</title>"),
    "</head>", "<body style=\"font-family:'Times New Roman',serif;font-size:11pt\">",
    if (!is.null(title)) paste0("<p><b>", safe(title), "</b></p>"),
    "<table style=\"border-collapse:collapse\">",
    paste0("<thead>", row(names(cells), "th",
                          paste0("border-top:", line, ";border-bottom:", line, ";")),
           "</thead>"),
    "<tbody>", body, "</tbody>", "</table>",
    paste0("<p><i>Note.</i> Percentages leave out missing answers. IQR = ",
           "interquartile range. Median and IQR use 1 = ",
           safe(attr(x, "level_names")[1]), " to ",
           length(attr(x, "level_names")), " = ",
           safe(attr(x, "level_names")[length(attr(x, "level_names"))]), ".</p>"),
    "</body>", "</html>")
}
