# Every test sees the unit warning at the frequency of a single call; the tests
# of the quiet period set their own.
old <- options(rtprep.unit_warning_interval = 0)
withr::defer(options(old), teardown_env())
