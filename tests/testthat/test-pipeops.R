test_that("column filters preserve unaffected feature types", {
  data = data.frame(
    x1 = as.numeric(1:20),
    x2 = as.numeric(2 * (1:20)),
    category = factor(rep(c("a", "b"), 10)),
    y = 1:20
  )
  task = mlr3::as_task_regr(data, target = "y", id = "mixed")

  out = mlr3pipelines::po("dropcor", cutoff = 0.9)$train(list(task))[[1L]]
  expect_setequal(out$feature_names, c("x1", "category"))
})

test_that("NA and Inf column cutoffs match their documented defaults", {
  expect_equal(mlr3pipelines::po("dropnacol")$param_set$values$cutoff, 0.05)
  expect_equal(mlr3pipelines::po("dropinfcol")$param_set$values$cutoff, 0.05)

  na_task = mlr3::as_task_regr(
    data.frame(x = c(NA, 2:5), y = 1:5),
    target = "y"
  )
  na_out = mlr3pipelines::po("dropnacol", cutoff = 0.2)$train(
    list(na_task)
  )[[1L]]
  expect_equal(na_out$feature_names, "x")

  inf_task = suppressWarnings(mlr3::as_task_regr(
    data.frame(x = c(Inf, 2:5), y = 1:5),
    target = "y"
  ))
  inf_out = suppressWarnings(
    mlr3pipelines::po("dropinfcol", cutoff = 0.2)$train(list(inf_task))[[1L]]
  )
  expect_equal(inf_out$feature_names, "x")
})

test_that("PCA defaults work and scaling is honored", {
  task = mlr3::as_task_regr(
    data.frame(x1 = 1:20, x2 = 1000 * (1:20)^2, y = 1:20),
    target = "y"
  )

  default_op = mlr3pipelines::po("pca_explained")
  default_out = default_op$train(list(task$clone()))[[1L]]
  expect_true(length(default_out$feature_names) >= 1L)

  scaled_op = mlr3pipelines::po(
    "pca_explained",
    var. = 0.9,
    center = TRUE,
    scale. = TRUE
  )
  scaled_op$train(list(task$clone()))
  expect_true(is.numeric(scaled_op$state$model$scale))
})

test_that("LOCF modes operate on numeric vectors", {
  task = suppressWarnings(mlr3::as_task_regr(
    data.frame(x = c(1, NA, Inf, 4), y = 1:4),
    target = "y"
  ))

  for (mode in c("na", "inf", "both")) {
    op = mlr3pipelines::po("imputelocf", impute_on = mode)
    expect_no_error(suppressWarnings(op$train(list(task$clone()))))
  }
})

test_that("target filter validates percentile order", {
  task = mlr3::as_task_regr(data.frame(x = 1:10, y = 1:10), target = "y")
  op = mlr3pipelines::po(
    "filterregrtarget",
    lower_percentile = 0.9,
    upper_percentile = 0.1
  )
  expect_error(op$train(list(task)), "must not exceed")
})

test_that("resampling group roles do not change fitted preprocessing", {
  train = mlr3::as_task_regr(
    data.frame(year = rep(2020L, 10), x = 0:9, y = 0:9),
    target = "y"
  )
  train$set_col_roles("year", "group")
  test = mlr3::as_task_regr(
    data.frame(year = rep(2021L, 2), x = c(-100L, 100L), y = c(0L, 0L)),
    target = "y"
  )
  test$set_col_roles("year", "group")

  uniform = mlr3pipelines::po("uniform")
  uniform$train(list(train$clone()))
  uniform_test = uniform$predict(list(test$clone()))[[1L]]
  expect_equal(uniform_test$data(cols = "x")[[1L]], c(0, 1))

  winsorize = mlr3pipelines::po("winsorize", lower = 0.1, upper = 0.9)
  winsorize$train(list(train$clone()))
  winsorized_test = winsorize$predict(list(test$clone()))[[1L]]
  expect_equal(winsorized_test$data(cols = "x")[[1L]], c(0.9, 8.1))
})
