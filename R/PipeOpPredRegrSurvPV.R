#' @title PipeOpPredRegrSurvPV
#' @name mlr_pipeops_trafopred_regrsurv_pv
#'
#' @description
#' Transform [PredictionRegr][mlr3::PredictionRegr] to [PredictionSurv].
#' For the *pv* reduction the prediction from the regression model already is one
#' the survival scale. This makes it possible to directly use the prediction from 
#' the regression model without needing to transform it back into the survival scale. 
#'
#' @section Dictionary:
#' This [PipeOp][mlr3pipelines::PipeOp] can be instantiated via the
#' [dictionary][mlr3misc::Dictionary] [mlr3pipelines::mlr_pipeops]
#' or with the associated sugar function [mlr3pipelines::po()]:
#' ```
#' PipeOpPredRegrSurvPV$new()
#' mlr_pipeops$get("trafopred_regrsurv_pv")
#' po("trafopred_regrsurv_pv")
#' ```
#'
#' @section Input and Output Channels:
#' The input is a [PredictionRegr][mlr3::PredictionRegr] and a
#' [data.table][data.table::data.table] containing the transformed data.
#' The output is the input [PredictionRegr][mlr3::PredictionRegr]
#' transformed to a [PredictionSurv].
#' Only works during prediction phase.
#'
#' @section Parameters:
#' * `response_trafo` :: `function` | `NULL`\cr
#' Optional transformation applied to the regression prediction before it is
#' mapped to the survival scale, e.g. `stats::plogis` for a learner fitted on
#' an unbounded scale. Default `NULL` (identity).
#'
#' @section Predictions:
#' * `crank` is the negative regression prediction, `-response`, taken before
#' `response_trafo` and before any clipping, so that ties are not introduced.
#' * For `predict_type = "survival"` the (transformed) prediction is the survival
#' probability \eqn{S(\tau)} and is returned as `distr`, a one-column survival
#' matrix with column name `tau`. Values outside \eqn{[0, 1]} are clipped with
#' a warning that states how many values were affected.
#' * For `predict_type = "rmst"` the (transformed) prediction is the restricted
#' mean survival time up to \eqn{\tau}. It is returned as `response`, clipped
#' to \eqn{[0, \tau]} with a warning in the same way; no `distr` is returned.
#'
#' The `distr` prediction carries information about \eqn{S(\tau)} only. Measures
#' evaluated at \eqn{\tau}, such as `msr("surv.brier", times = tau,
#' integrated = FALSE)`, are valid. Measures that use the whole distribution
#' (integrated Brier/Graf score, log-loss, RCLL, D-calibration) run without error,
#' but their results are meaningless, because the matrix implies
#' \eqn{S(t) = 1} before \eqn{\tau} and \eqn{S(t) = S(\tau)} after it.
#'
#' A transformation applied after fitting is not the same model as a link
#' function inside the learner (e.g. a GEE with logit or cloglog link on the
#' pseudo-values). Where a learner with a suitable link is available, it is
#' preferable to `response_trafo`.
#'
#' @references
#' `r format_bib("piller_2026")`
#' @seealso [pipeline_survtoregr_pv]
#' @family Transformation PipeOps
#' @export
PipeOpPredRegrSurvPV <- R6Class("PipeOpPredRegrSurvPV",
  inherit = mlr3pipelines::PipeOp,

  public = list(
    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    #' @param id (character(1))\cr
    #' Identifier of the resulting object.
    #' @param param_vals (`list()`)\cr
    #' List of hyperparameter settings.
    initialize = function(id = "trafopred_regrsurv_pv", param_vals = list()) {
      param_set = paradox::ps(
        response_trafo = paradox::p_uty(default = NULL, tags = "predict",
          custom_check = function(x) checkmate::check_function(x, null.ok = TRUE))
      )
      super$initialize(
      id = id,
      param_set = param_set,
      param_vals = param_vals,
      input = data.table(
        name = c("input", "data"),
        train = c("NULL", "NULL"),
        predict = c("PredictionRegr", "list")
        ),
      output = data.table(
        name = "output",
        train = "NULL",
        predict = "PredictionSurv"
        )
      )
    }
  ),

   active = list(
     #' @field predict_type (`character(1)`)\cr
     #' Returns the active predict type of this PipeOp, which is `"distr"`
     predict_type = function(rhs) {
       if (!missing(rhs) && !identical(rhs, "distr")) stop("predict_type is read-only!")
       "distr"
     }
   ),

    private = list(
      .predict = function(input) {
        pred = input[[1]]
        data = input[[2]]

        tau = data$tau
        type = data$predict_type
        response = pred$response

        # the regression prediction is already on the survival scale; the
        # ranking uses it unchanged so that clipping does not create ties
        crank = -response

        trafo = self$param_set$values$response_trafo
        if (!is.null(trafo)) {
          response = trafo(response)
          checkmate::assert_numeric(response, len = length(crank), .var.name = "response_trafo(response)")
        }

        upper = if (identical(type, "rmst")) tau else 1
        what = if (identical(type, "rmst")) "restricted mean survival times" else "survival probabilities"
        value = clip_range(response, upper, what)

        truth = survival::Surv(data$times, data$status)
        p = if (identical(type, "rmst")) {
          PredictionSurv$new(row_ids = data$row_ids, truth = truth,
                             crank = crank, response = value)
        } else {
          PredictionSurv$new(row_ids = data$row_ids, truth = truth, crank = crank,
            distr = matrix(value, ncol = 1L, dimnames = list(NULL, as.character(tau))))
        }

        list(p)
      },

      .train = function(input) {
        self$state = list()
        list(input)
      }
  )
)

register_pipeop("trafopred_regrsurv_pv", PipeOpPredRegrSurvPV)
