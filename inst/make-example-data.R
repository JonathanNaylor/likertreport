# Invented answers, made with a fixed random seed.
set.seed(2026)
agree <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")
answer <- function(p, missing = 0) {
  x <- sample(agree, 60, replace = TRUE, prob = p)
  x[sample(60, missing)] <- NA
  x
}
study_support <- data.frame(
  clear_feedback = answer(c(5, 12, 18, 45, 20)),
  enough_time = answer(c(15, 30, 20, 25, 10), 2),
  felt_lost = answer(c(5, 15, 15, 40, 25), 1),
  library_helped = answer(c(3, 7, 25, 40, 25), 3),
  stringsAsFactors = FALSE
)
save(study_support, file = "data/study_support.rda", version = 2)
