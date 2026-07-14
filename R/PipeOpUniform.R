#' @title Uniformize Numeric Features via ECDF
#' @name mlr_pipeops_uniform
#'
#' @description
#' This PipeOp transforms numeric features by applying the empirical cumulative distribution
#' function (ECDF) to each predictor. This maps the feature values to the \[0, 1\] interval.
#' The ECDF is fitted on the training data and reused unchanged during
#' prediction. Task group roles are reserved for resampling and do not alter
#' this transformation.
#'
#' @section Parameters:
#' The parameters are inherited from [`PipeOpTaskPreprocSimple`][mlr3pipelines::PipeOpTaskPreprocSimple],
#' as well as the following parameter:
#' * `na.rm` :: `logical(1)`\cr
#'   Whether to ignore missing values when computing the ECDF. Default is `TRUE`.
#'
#' @export PipeOpUniform
PipeOpUniform = R6::R6Class(
  "PipeOpUniform",
  inherit = mlr3pipelines::PipeOpTaskPreprocSimple,
  public = list(
    #' @description Constructor.
    #' @param id (`character(1)`)\cr
    #'   Identifier of resulting object, default `"uniformization"`.
    #' @param param_vals (named `list()`)\cr
    #'   List of hyperparameter settings. Default is `list()`.
    initialize = function(id = "uniformization", param_vals = list()) {
      ps = ps(na.rm = p_lgl(default = TRUE, tags = "uniformize"))
      ps$values = list(na.rm = TRUE)
      super$initialize(
        id = id,
        param_set = ps,
        param_vals = param_vals,
        feature_types = c("numeric", "integer")
      )
    }
  ),
  private = list(
    # Select only numeric (and integer) feature columns.
    .select_cols = function(task) {
      task$feature_types[type %in% c("numeric", "integer"), "id"][[1L]]
    },

    # Compute and store one training ECDF for each numeric feature.
    .get_state = function(task) {
      numeric_cols = private$.select_cols(task)
      if (length(numeric_cols) == 0) {
        return(list(cols = numeric_cols))
      }
      data_dt = task$data(cols = numeric_cols)
      na_ignore = self$param_set$get_values()$`na.rm`
      state_list = list(cols = numeric_cols)
      for (col in numeric_cols) {
        vals = data_dt[[col]]
        if (na_ignore) {
          vals = vals[!is.na(vals)]
        }
        if (length(vals) == 0L) {
          stop("Cannot fit ECDF for all-missing feature: ", col)
        }
        state_list[[col]] = ecdf(vals)
      }
      state_list
    },

    # Apply the stored ECDF functions to transform the data.
    .transform = function(task) {
      numeric_cols = self$state$cols
      if (length(numeric_cols) == 0) {
        return(task)
      }
      data_dt = task$data(cols = numeric_cols)
      for (col in numeric_cols) {
        ecdf_fun = self$state[[col]]
        idx = !is.na(data_dt[[col]])
        data_dt[[col]][idx] = ecdf_fun(data_dt[[col]][idx])
      }
      task$select(setdiff(task$feature_names, numeric_cols))$cbind(data_dt)
      return(task)
    }
  )
)

# task_ = tsk("mtcars")
# pipe = PipeOpUniform$new()
# pipe$param_set
# task_$data()
# y = pipe$train(list(task_))
# y$output$data()

#' @include zzz.R
register_po("uniform", PipeOpUniform)
