# Builds tests/testthat/fixtures/generator-reference.rds: what the seeded calls
# of r_contaminated() and r_contaminated_simulation() specified in
# helper-reference.R return, as a named list with one data frame per call. See
# test-generate-reference.R for what the fixture is for and when an entry may
# change.
#
# Run from the repository root with the package loaded by devtools, sourcing
# this file. Each entry is seeded by its name, so two runs on the same code
# write the same entries, and a run after a change moves only the entries
# whose call the change reaches.

source(file.path("tests", "testthat", "helper-reference.R"))

calls <- .generator_calls()
entries <- lapply(
  stats::setNames(names(calls), names(calls)),
  function(name) .reference_value(name, calls[[name]])
)

saveRDS(
  entries,
  file.path("tests", "testthat", "fixtures", "generator-reference.rds"),
  compress = "xz"
)
