# ============================================================
# QUASAR — qsr_panel(sources = ) and qsr_report() with ML models
# ============================================================

test_that("qsr_panel(sources = ) joins datasets registered by name", {
  qsr_reset()
  qsr_data(data.frame(id = 1:3, x = c(10, 20, 30)), name = "wave1")
  qsr_data(data.frame(id = 1:3, y = c(1, 2, 3)), name = "wave2")

  p <- qsr_panel(join_by = "id", sources = c("wave1", "wave2"), register = FALSE)

  expect_equal(nrow(p), 3)
  expect_equal(p$x[order(p$id)], c(10, 20, 30))
  expect_equal(p$y[order(p$id)], c(1, 2, 3))
})

test_that("qsr_panel(sources = ) stops on an unknown name and lists the available ones", {
  qsr_reset()
  qsr_data(data.frame(id = 1:3, x = 1:3), name = "wave1")

  expect_error(qsr_panel(join_by = "id", sources = c("wave1", "wave9")), "wave9")
})

test_that("qsr_report() skips models without a coefficient table", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("modelsummary")
  skip_if_not_installed("rpart")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  qsr_reset()
  qsr_data(mtcars)
  qsr_model(mpg ~ wt + hp, name = "ols")
  suppressMessages(qsr_ml(mpg ~ wt + hp, method = "tree", name = "tree"))

  out_dir <- file.path(tempdir(), "quasar_report_ml")
  if (dir.exists(out_dir)) unlink(out_dir, recursive = TRUE)
  path <- qsr_report(output_format = "html", output_dir = out_dir)

  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_true(file.exists(path))
  expect_match(html, "Not tabulated \\(no coefficient table\\): tree")
  expect_match(html, "wt")
})
