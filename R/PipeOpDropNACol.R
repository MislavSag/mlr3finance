#' @title Drop NA Columns
#' @name mlr_pipeops_dropnacol
#'
#' @description
#' Drops columns with more than a certain fraction of missing values.
#'
#' @section Parameters:
#' The parameters are the parameters inherited from [`PipeOpTaskPreprocSimple`][mlr3pipelines::PipeOpTaskPreprocSimple],
#' as well as the following parameters:
#' * `cutoff` :: `numeric(1)`\cr
#'  Fraction of missing values above which a column is dropped.
#'  Default is `0.05`.
#'
#' @export PipeOpDropNACol
PipeOpDropNACol = R6::R6Class(
  "PipeOpDropNACol",
  inherit = mlr3pipelines::PipeOpTaskPreprocSimple,
  public = list(
    #' @description Constructor.
    #' @param id (`character(1)`)\cr
    #'   Identifier of resulting object, default `"drop.nacol"`.
    #' @param param_vals (named `list()`)\cr
    #'   List of hyperparameter settings, overwriting the hyperparameter settings that would
    #'   otherwise be set during construction. Default `list()`.
    initialize = function(id = "dropnacol", param_vals = list()) {
      ps = ps(
        cutoff = p_dbl(default = 0.05, lower = 0, upper = 1, tags = c("dropnacol_tag"))
      )
      ps$values = list(cutoff = 0.05)
      super$initialize(id, param_set = ps, param_vals = param_vals)
    }
  ),

  private = list(
    .get_state = function(task) {
      pv = self$param_set$get_values(tags = "dropnacol_tag")
      features_names = task$feature_names
      data = task$data(cols = features_names)
      drop = vapply(
        data,
        function(column) mean(is.na(column)) > pv$cutoff,
        logical(1)
      )
      list(drop_cols = colnames(data)[drop])
    },

    .transform = function(task) {
      task$select(setdiff(task$feature_names, self$state$drop_cols))
    }
  )
)

#' @include zzz.R
register_po("dropnacol", PipeOpDropNACol)
