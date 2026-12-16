# Six participants whose every statistic was tallied by hand: each fails exactly
# one criterion of participant_cases_criteria() (p1 fails none). Trials are in
# the order given by the cell and position, `lost` marks what the trial screen
# dropped. Response times are constant within a participant except p3's
# dropped trials.
participant_cases <- function() {
  one <- function(id, cell, n, rt, correct, lost = rep(FALSE, n)) {
    data.frame(
      id = id, cell = cell, rt = rt, correct = correct, keep = !lost,
      stringsAsFactors = FALSE
    )
  }
  rows <- function(id, n_a, n_b, rt, correct_a, correct_b, lost_a = 0L,
                   lost_b = 0L, rt_lost = rt) {
    lost <- function(n, k) seq_len(n) <= k
    a <- one(
      id, "A", n_a, ifelse(lost(n_a, lost_a), rt_lost, rt), correct_a,
      lost(n_a, lost_a)
    )
    b <- one(
      id, "B", n_b, ifelse(lost(n_b, lost_b), rt_lost, rt), correct_b,
      lost(n_b, lost_b)
    )
    rbind(a, b)
  }
  last_wrong <- c(rep(TRUE, 9), FALSE)
  p3_correct <- c(TRUE, FALSE, FALSE, FALSE, rep(TRUE, 6))
  dat <- rbind(
    rows("p1", 10, 10, 0.60, last_wrong, last_wrong),
    rows("p2", 10, 10, 0.62, rep(c(TRUE, FALSE), 5), rep(c(TRUE, FALSE), 5)),
    rows("p3", 10, 10, 0.58, p3_correct, p3_correct,
      lost_a = 4L,
      lost_b = 4L, rt_lost = 2.0
    ),
    rows("p4", 10, 10, 0.61, c(rep(TRUE, 7), rep(FALSE, 3)),
      c(rep(FALSE, 6), rep(TRUE, 4)),
      lost_b = 6L
    ),
    rows("p5", 5, 5, 0.59, rep(TRUE, 5), rep(TRUE, 5)),
    rows("p6", 10, 10, 1.20, last_wrong, last_wrong)
  )
  rownames(dat) <- NULL
  dat
}

participant_cases_criteria <- function() {
  list(
    participant_accuracy(0.6, "kept"),
    participant_lost(0.35),
    participant_trials(12),
    participant_trials(5, per = "cell"),
    participant_rt(rule_mad(3), "mean", "kept")
  )
}

screen_cases <- function(dat, criteria = participant_cases_criteria(), ...) {
  screen_participants(
    dat$id, criteria,
    rt = dat$rt, response = dat$correct, keep = dat$keep,
    condition = dat$cell, ...
  )
}
