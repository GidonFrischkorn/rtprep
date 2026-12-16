d <- methods_data()
by <- d[c("id", "condition")]

# Base plots are drawn to a null device; the test is that they run, return the
# screen and say what they should, never what they look like.
draw <- function(expr) {
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  force(expr)
}

test_that("plot() of a screen runs on one cell and returns the screen", {
  scr <- rt_screen(d$rt, rule_mad(2.5))
  out <- draw(expect_no_message(plot(scr, d$rt)))
  expect_identical(out, scr)
})

test_that("plot() of a screen runs on many cells without a message", {
  scr <- methods_screen(d)
  expect_no_message(out <- draw(plot(scr, d$rt)))
  expect_identical(out, scr)
  expect_no_message(draw(plot(scr, d$rt, cells = 1:3)))
  expect_no_message(draw(plot(scr, d$rt, cells = seq_len(8) %in% c(2, 5))))
})

test_that("plot() runs without bounds, all kept, all excluded, all missing", {
  rt <- c(0.5, 0.6, 0.7, 0.8)
  expect_no_error(draw(plot(rt_screen(rt, rule_none()), rt)))
  expect_no_error(draw(plot(rt_screen(rt, rule_cutoff(0, 5)), rt)))
  expect_no_error(draw(plot(rt_screen(rt, rule_cutoff(2, 5)), rt)))
  miss <- rep(NA_real_, 4)
  expect_no_error(draw(plot(rt_screen(miss, rule_mad(2.5)), miss)))
})

test_that("plot() draws a rule whose bound is infinite or missing", {
  scr <- methods_screen(d)
  fits <- attr(scr, "fits")
  fits$upper[1] <- Inf
  fits$lower[2] <- -Inf
  fits$lower[3] <- NA
  attr(scr, "fits") <- fits
  expect_no_error(draw(plot(scr, d$rt)))
  skip_if_not_installed("ggplot2")
  expect_no_error(ggplot2::ggplot_build(ggplot2::autoplot(scr, d$rt)))
})

test_that("plot() draws a composite rule's stage bounds", {
  scr <- rt_screen(d$rt, rule_then(rule_cutoff(0.18, 3), rule_mad(2.5)))
  expect_no_error(draw(plot(scr, d$rt)))
})

test_that("plot() of many cells draws one pooled panel and says so once", {
  big <- d
  big$cell <- rep(seq_len(40), length.out = nrow(big))
  scr <- rt_screen(big$rt, rule_mad(2.5), .by = big$cell)
  expect_message(draw(plot(scr, big$rt)), "pooled", fixed = FALSE)
  msgs <- 0L
  withCallingHandlers(
    draw(plot(scr, big$rt, max_cells = 4L)),
    message = function(m) {
      msgs <<- msgs + 1L
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(msgs, 1L)
})

test_that("plot() of a screen without a cell index is drawn pooled", {
  scr <- methods_screen(d)
  attr(scr, "group_id") <- NULL
  attr(scr, "group_keys") <- NULL
  expect_message(draw(plot(scr, d$rt)), "cell")
})

test_that("plot() says what is wrong with its arguments", {
  scr <- methods_screen(d)
  expect_error(
    plot(scr), "A screen holds no response times. Pass them: plot(x, rt).",
    fixed = TRUE
  )
  expect_error(
    plot(scr, d$rt[-1]),
    paste0(
      "'rt' must be a numeric vector with one value per row of the screen ",
      "(n = 800)."
    ),
    fixed = TRUE
  )
  expect_error(plot(scr, as.character(d$rt)), "numeric vector")
  expect_error(
    plot(scr, d$rt, cells = 1:9),
    "'cells' must name at most 12 cells of the screen (it has 8).",
    fixed = TRUE
  )
  expect_error(plot(scr, d$rt, cells = 20L), "'cells' must name")
  expect_error(plot(scr, d$rt, max_cells = 2L, cells = 1:3), "at most 2 cells")
})

test_that("autoplot() of a screen returns a ggplot of the drawn trials", {
  skip_if_not_installed("ggplot2")
  scr <- methods_screen(d)
  p <- ggplot2::autoplot(scr, d$rt)

  expect_s3_class(p, "ggplot")
  expect_identical(nrow(p$data), sum(is.finite(d$rt)))
  expect_named(p$data, c("rt", "status", "cell"), ignore.order = TRUE)
  expect_identical(sum(p$data$status == "excluded"), sum(!scr$.keep) - 2L)
  expect_identical(sum(p$data$status == "kept"), sum(scr$.keep))
  expect_identical(nlevels(p$data$cell), 8L)
  expect_true("id = p1, condition = easy" %in% levels(p$data$cell))
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("autoplot() draws a cell's bounds at median +- 2.5 MAD", {
  skip_if_not_installed("ggplot2")
  scr <- methods_screen(d)
  p <- ggplot2::autoplot(scr, d$rt)
  rt1 <- d$rt[d$id == "p1" & d$condition == "easy" & !is.na(d$rt)]
  expected <- stats::median(rt1) +
    c(-1, 1) * 2.5 * 1.4826 * stats::mad(rt1, constant = 1)
  is_bound <- function(l) inherits(l$geom, "GeomVline")
  bound_layer <- Filter(is_bound, p$layers)[[1]]
  got <- bound_layer$data
  got <- got$bound[got$cell == "id = p1, condition = easy"]
  expect_equal(sort(got), sort(expected))
})

test_that("autoplot() with cells = 2 holds that cell's trials only", {
  skip_if_not_installed("ggplot2")
  scr <- methods_screen(d)
  p <- ggplot2::autoplot(scr, d$rt, cells = 2)
  expect_identical(nlevels(droplevels(p$data$cell)), 1L)
  in2 <- d$id == "p1" & d$condition == "easy" & !is.na(d$rt)
  expect_identical(nrow(p$data), sum(in2))
  expect_equal(sort(p$data$rt), sort(d$rt[in2]))
})

test_that("autoplot() runs on one cell, no bounds, all kept and all excluded", {
  skip_if_not_installed("ggplot2")
  rt <- c(0.5, 0.6, 0.7, 0.8)
  for (rule in list(rule_none(), rule_cutoff(0, 5), rule_cutoff(2, 5))) {
    p <- ggplot2::autoplot(rt_screen(rt, rule), rt)
    expect_s3_class(p, "ggplot")
    expect_identical(nrow(p$data), 4L)
    expect_no_error(ggplot2::ggplot_build(p))
  }
  expect_error(
    ggplot2::autoplot(rt_screen(rt, rule_none())), "autoplot(x, rt)",
    fixed = TRUE
  )
})

test_that("plot() of a comparison draws with base graphics and returns it", {
  cmp <- screen_compare(
    d$rt, list(mad = rule_mad(2.5), cutoff = rule_cutoff(0.18, 3))
  )
  expect_identical(draw(plot(cmp)), cmp)
})

test_that("plot() of a comparison does not call ggplot2", {
  skip_if_not_installed("ggplot2")
  cmp <- screen_compare(d$rt, list(mad = rule_mad(2.5), sd = rule_sd(3)))
  called <- FALSE
  trace_fun <- function(...) called <<- TRUE
  suppressMessages(trace(
    ggplot2::ggplot, trace_fun,
    print = FALSE, where = asNamespace("ggplot2")
  ))
  withr::defer(suppressMessages(untrace(
    ggplot2::ggplot,
    where = asNamespace("ggplot2")
  )))
  draw(plot(cmp))
  expect_false(called)
})

test_that("autoplot() of a comparison has one row per rule", {
  skip_if_not_installed("ggplot2")
  cmp <- screen_compare(
    d$rt,
    list(mad = rule_mad(2.5), cutoff = rule_cutoff(0.18, 3), sd = rule_sd(3))
  )
  p <- ggplot2::autoplot(cmp)
  expect_s3_class(p, "ggplot")
  expect_identical(nrow(p$data), 3L)
  expect_named(p$data, c("rule", "drop_rate"))
  expect_equal(
    p$data$drop_rate[
      match(c("mad", "cutoff", "sd"), as.character(p$data$rule))
    ],
    unname(colMeans(!cmp$keep))
  )
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("plot() on a grouped tibble is not the screen method", {
  skip_if_not_installed("dplyr")
  g <- dplyr::group_by(dplyr::as_tibble(methods_screen(d)), .keep)
  expect_false(inherits(g, "rtprep_screen"))
})

test_that("plot() with no cell chosen gives the cells message", {
  scr <- methods_screen(d)
  msg <- "'cells' must name at most 12 cells of the screen (it has 8)."
  expect_error(plot(scr, d$rt, cells = integer(0)), msg, fixed = TRUE)
  expect_error(plot(scr, d$rt, cells = rep(FALSE, 8)), msg, fixed = TRUE)
})

test_that("plot() says that y is positional when rt is named", {
  scr <- methods_screen(d)
  expect_error(plot(scr, rt = d$rt), "positional")
})

test_that("autoplot() with nothing to draw builds one empty panel", {
  skip_if_not_installed("ggplot2")
  miss <- rep(NA_real_, 20)
  p <- ggplot2::autoplot(rt_screen(miss, rule_mad(2.5)), miss)
  expect_identical(nrow(p$data), 0L)
  expect_no_error(ggplot2::ggplot_build(p))
  scr <- methods_screen(d)
  p0 <- ggplot2::autoplot(scr, d$rt, cells = 1)
  expect_no_error(ggplot2::ggplot_build(p0))
})

test_that("a screen refused after mutate() names mutate()", {
  skip_if_not_installed("dplyr")
  scr <- dplyr::mutate(methods_screen(d), z = 1)
  expect_error(summary(scr), "mutate()", fixed = TRUE)
})
