# likertreport

An R package that turns Likert survey answers into a table and plain results sentences for a dissertation, thesis or report.

```r
install.packages("likertreport", repos = c("https://jonathannaylor.r-universe.dev", "https://cloud.r-project.org"))
```

```r
library(likertreport)
agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")
result <- likert_table(study_support, levels = agree)
result
likert_sentences(result)
write_likert(result, "table.doc", title = "Table 1. Views on study support")
```

- **Table:** counts, percentages, median and interquartile range for each item. Missing answers are always shown.
- **Sentences:** one per item, ready to edit.
- **Files:** Word, web page, Markdown or CSV.
- **Negatively worded items:** `reverse_items()` turns them round for scale scores.

It needs nothing beyond base R. For charts, try the [likert](https://cran.r-project.org/package=likert) package.

The example survey is invented. Written by Jonathan Naylor at [The Academic Papers UK](https://www.theacademicpapers.co.uk/), with AI help. MIT licence.
