test_that("the citation entry carries the version it is given, not a fixed one", {
  entry <- utils::readCitationFile(
    system.file("CITATION", package = "rtprep"),
    meta = list(Version = "9.9.9")
  )
  expect_match(entry[[1]]$note, "R package version 9.9.9", fixed = TRUE)
  plain <- format(entry, style = "text")
  expect_match(plain, "R package version 9.9.9", fixed = TRUE)
  expect_false(grepl("0.1.1", plain, fixed = TRUE))
})
