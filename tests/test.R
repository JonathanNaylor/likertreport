library(likertreport)
agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")
fails <- function(code, pattern) {
  m <- tryCatch({ force(code); "no error" }, error = conditionMessage)
  if (!grepl(pattern, m, fixed = TRUE)) stop("expected '", pattern, "', got '", m, "'")
}

# Counts, percentages, median and IQR against values worked out by hand
d <- data.frame(a = c(1, 2, 4, 4, 5, NA), b = c(3, 3, 3, 3, 3, 3))
t1 <- likert_table(d, levels = 1:5, level_names = agree)
stopifnot(t1$n == c(5, 6), t1$missing == c(1, 0), t1$n_4 == c(2, 0),
          t1$pct_4 == c(40, 0), t1$median == c(4, 3), t1$iqr == c(2, 0))
stopifnot(all.equal(rowSums(as.data.frame(t1)[paste0("pct_", 1:5)]), c(100, 100), check.attributes = FALSE))
stopifnot(likert_sentences(t1)[1] == paste0(
  "3 of the 5 respondents who answered (60.0%) chose \"Strongly agree\" or \"Agree\" ",
  "for \"a\" (median = 4, IQR = 2). 1 answer was missing."))
stopifnot(grepl("^2 of the 5 .*\"Strongly disagree\" or \"Disagree\"", likert_sentences(t1, "negative")[1]))
# Everyone neutral: a tie at zero is said, not hidden
stopifnot(grepl("^0 of the 6 .*the same number chose", likert_sentences(t1)[2]))

# Words, factors and numbers give the same table
w <- data.frame(a = agree[d$a], b = agree[d$b])
f <- data.frame(lapply(w, factor, levels = agree))
stopifnot(identical(likert_table(w, levels = agree), likert_table(f)))
stopifnot(identical(as.data.frame(likert_table(w, levels = agree))[-1], as.data.frame(t1)[-1]))

# One item, one respondent, two options, nobody answering, blanks
one <- likert_table(data.frame(q = "Yes"), levels = c("No", "Yes"))
stopifnot(nrow(one) == 1, one$pct_2 == 100, one$median == 2)
none <- likert_table(data.frame(q = c(NA, "")), levels = c("No", "Yes"))
stopifnot(none$n == 0, none$missing == 2, grepl("No respondents", likert_sentences(none)))
invisible(capture.output(print(none)))
stopifnot(format(none)$Median == "-")

# Halves round up
h <- likert_table(data.frame(q = rep(1:2, c(1, 7))), levels = 1:2, digits = 0)
stopifnot(format(h)[["1"]] == "1 (13%)", format(h)[["2"]] == "7 (88%)")

# Reversing keeps the type and undoes itself
r <- reverse_items(d, "a", 1:5)
stopifnot(identical(r$a, c(5, 4, 2, 2, 1, NA)), identical(reverse_items(r, "a", 1:5), d))
rf <- reverse_items(f, "a")
stopifnot(is.factor(rf$a), identical(levels(rf$a), agree), identical(reverse_items(rf, "a"), f))

# Clear errors
fails(likert_table(w), "Give the answer options")
fails(likert_table(w, levels = agree[-1]), "not in `levels`: Strongly disagree")
fails(likert_table(w, "zz", agree), "not in the data: zz")
fails(likert_table(w, levels = agree, labels = "x"), "one label for each item")
fails(likert_table(1:3), "must be a data frame")
fails(likert_sentences(w), "made by likert_table")
fails(write_likert(t1, "x.xlsx"), "must end in")

# Files
odd <- likert_table(d, levels = 1:5, labels = c("A < B & C | D", "caf\u00e9"))
for (e in c("doc", "html", "md", "csv")) {
  p <- tempfile(fileext = paste0(".", e))
  write_likert(odd, p, title = "Table 1 & more")
  txt <- paste(readLines(p, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  stopifnot(grepl("caf\u00e9", txt, fixed = TRUE), grepl("2 (40.0%)", txt, fixed = TRUE))
  if (e %in% c("doc", "html")) stopifnot(grepl("A &lt; B &amp; C", txt, fixed = TRUE))
  if (e == "md") stopifnot(grepl("C \\| D", txt, fixed = TRUE))
}
stopifnot(identical(utils::read.csv(p, check.names = FALSE)$n, 5:6))

# Subsetting keeps a usable table
stopifnot(length(likert_sentences(t1[2, ])) == 1, identical(t1$n[1], 5))
