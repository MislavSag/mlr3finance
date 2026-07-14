test_that("grouped resamplings return actual task row IDs", {
  data = data.frame(
    row_id = seq_len(15L),
    trade_date = rep(as.Date("2020-01-01") + 0:4, each = 3L),
    x = seq_len(15L),
    y = seq_len(15L)
  )
  task = mlr3::as_task_regr(data, target = "y", id = "panel")
  task$set_col_roles("trade_date", "group")
  task$col_roles$feature = setdiff(task$col_roles$feature, "row_id")

  # Leave non-contiguous row IDs so positions and row IDs differ.
  task$filter(c(2L, 3L, 5L, 6L, 8L, 9L, 11L, 12L, 14L, 15L))

  gap_cv = mlr3::rsmp(
    "gap_cv",
    initial_window = 2L,
    horizon = 1L,
    gap = 0L,
    step = 1L,
    rolling = FALSE
  )
  gap_cv$instantiate(task)
  expect_equal(gap_cv$train_set(1L), c(2L, 3L, 5L, 6L))
  expect_equal(gap_cv$test_set(1L), c(8L, 9L))

  holdout_fix = mlr3::rsmp(
    "holdout_gap_fix",
    initial_window = 2L,
    horizon = 1L,
    gap = 0L
  )
  holdout_fix$instantiate(task)
  expect_equal(holdout_fix$train_set(1L), c(2L, 3L, 5L, 6L))
  expect_equal(holdout_fix$test_set(1L), c(8L, 9L))

  holdout_ratio = mlr3::rsmp("holdout_gap_ratio", ratio = 0.4, gap = 0L)
  holdout_ratio$instantiate(task)
  expect_equal(holdout_ratio$train_set(1L), c(2L, 3L, 5L, 6L))
  expect_equal(
    holdout_ratio$test_set(1L),
    c(8L, 9L, 11L, 12L, 14L, 15L)
  )
})
