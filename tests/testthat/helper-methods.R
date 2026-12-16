# One screen the method tests share: rt_example with two response times
# removed, screened by participant and condition (8 cells). Every expectation
# is a tally from `.keep`, `.reason` and the input columns, not a call to the
# method under test.
methods_data <- function() {
  d <- rt_example
  d$rt[c(3, 250)] <- NA
  d
}

methods_screen <- function(d = methods_data(), rule = rule_mad(2.5)) {
  rt_screen(d$rt, rule, .by = d[c("id", "condition")])
}

# A rule that gives a reason of its own, so that custom reason columns are
# exercised: responses over 1.5 s are "lapse".
methods_lapse_rule <- function() {
  rule_custom("lapse", function(rt) rt <= 1.5, reason = "lapse")
}
