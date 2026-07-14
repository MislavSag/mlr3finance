#' @title Winsorize Numeric Features
#' @name mlr_pipeops_winsorize
#'
#' @description
#' Caps numeric features at lower and upper training-sample quantiles. The
#' fitted thresholds are reused unchanged during prediction. Task group roles
#' are reserved for resampling and do not alter this transformation.
#'
#' @section Parameters:
#' The parameters are inherited from
#' [`PipeOpTaskPreprocSimple`][mlr3pipelines::PipeOpTaskPreprocSimple], plus:
#' * `lower` :: `numeric(1)`\cr
#'   Lower percentile bound. Default is `0.01`.
#' * `upper` :: `numeric(1)`\cr
#'   Upper percentile bound. Default is `0.99`.
#' * `na.rm` :: `logical(1)`\cr
#'   Ignore missing values when computing quantiles. Default is `TRUE`.
#'
#' @export PipeOpWinsorize
PipeOpWinsorize = R6::R6Class(
  "PipeOpWinsorize",
  inherit = mlr3pipelines::PipeOpTaskPreprocSimple,
  public = list(
    #' @description Constructor.
    #' @param id (`character(1)`) Identifier. Default is `"winsorize"`.
    #' @param param_vals (named `list()`) Hyperparameter values.
    initialize = function(id = "winsorize", param_vals = list()) {
      ps = ps(
        lower = p_dbl(lower = 0, upper = 1, default = 0.01, tags = "winsorize"),
        upper = p_dbl(lower = 0, upper = 1, default = 0.99, tags = "winsorize"),
        na.rm = p_lgl(default = TRUE, tags = "winsorize")
      )
      ps$values = list(lower = 0.01, upper = 0.99, na.rm = TRUE)
      super$initialize(
        id = id,
        param_set = ps,
        param_vals = param_vals,
        feature_types = c("numeric", "integer")
      )
    }
  ),
  private = list(
    .select_cols = function(task) {
      task$feature_types[type %in% c("numeric", "integer"), "id"][[1L]]
    },

    .get_state = function(task) {
      numeric_cols = private$.select_cols(task)
      if (!length(numeric_cols)) {
        return(list(cols = numeric_cols))
      }

      params = self$param_set$get_values(tags = "winsorize")
      if (params$lower > params$upper) {
        stop("PipeOpWinsorize: 'lower' must not exceed 'upper'")
      }

      data_dt = task$data(cols = numeric_cols)
      low_vals = vapply(
        data_dt,
        stats::quantile,
        numeric(1),
        probs = params$lower,
        na.rm = params$`na.rm`,
        names = FALSE
      )
      high_vals = vapply(
        data_dt,
        stats::quantile,
        numeric(1),
        probs = params$upper,
        na.rm = params$`na.rm`,
        names = FALSE
      )
      list(cols = numeric_cols, low_vals = low_vals, high_vals = high_vals)
    },

    .transform = function(task) {
      numeric_cols = self$state$cols
      if (!length(numeric_cols)) {
        return(task)
      }

      data_dt = task$data(cols = numeric_cols)
      for (col in numeric_cols) {
        data_dt[[col]] = pmin(
          pmax(data_dt[[col]], self$state$low_vals[[col]]),
          self$state$high_vals[[col]]
        )
      }
      task$select(setdiff(task$feature_names, numeric_cols))$cbind(data_dt)
    }
  )
)

#' @include zzz.R
register_po("winsorize", PipeOpWinsorize)
