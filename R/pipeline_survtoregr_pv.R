#' @template pipeline
#' @templateVar pipeop [PipeOpTaskSurvRegrPV] and [PipeOpPredRegrSurvPV]
#' @templateVar id survtoregr_pv
#' @templateVar title Survival to Regression Reduction using PV
#' 
#' @param learner [LearnerRegr][mlr3::LearnerRegr]\cr
#' Regression learner to fit the transformed [TaskRegr][mlr3::TaskRegr].
#' @param tau (`numeric()`)\cr
#' Predefined time point for the *PV* reduction method. Observations with time larger than \eqn{\tau} are censored.
#' Must be less or equal to the maximum event time.
#' @param predict_type (`character`)\cr
#' Determines the target variable \eqn{\theta}. The parameter is directly used in the infinitesimal jackknife
#' calculation of *survival::pseudo()*. It has to be one of these thwo options:
#' "`survival`" (for the survival function) or "`rmst`" (for the restricted mean survival time).
#' Is set to "`survival`" per default.
#' @param pv_test (`character`)\cr
#' Determines wheter the pseudo-values gets calculated for the testset or not.
#' Has two options: "`none`" or "`influence`".
#' `"none"`: No additional calculation for the testset is done. The target *pv* is an all-NA target, with which
#' a *TaskRegr* can still work. 
#' `"influence"`: Builds the target from the stored influence function from .train().
#' Per default set to `"none"`.
#' @param response_trafo (`function` | `NULL`)\cr
#' Optional transformation of the regression prediction before it is mapped to
#' the survival scale, see [PipeOpPredRegrSurvPV]. Default `NULL` (identity).
#' @param graph_learner (`logical(1)`)\cr
#' If `TRUE` returns wraps the [Graph][mlr3pipelines::Graph] as a
#' [GraphLearner][mlr3pipelines::GraphLearner] otherwise (default) returns as a `Graph`.
#' 
#' @details
#' The pipeline consists of the following steps:
#'
#' 1. [PipeOpTaskSurvRegrPV] Converts [TaskSurv] to a [TaskRegr][mlr3::TaskRegr].
#' 2. A [LearnerRegr][mlr3::LearnerRegr] is fit and predicted on the new `TaskRegr`.
#' 3. [PipeOpPredRegrSurvPV] transforms the resulting [PredictionRegr][mlr3::PredictionRegr]
#' to [PredictionSurv].
#' 
#' @references
#' `r format_bib("piller_2026")`
#' 
#' @examplesIf  mlr3misc::require_namespaces(c("mlr3pipelines", "mlr3learners"), quietly = TRUE)
#'   library(mlr3)
#'   library(mlr3learners)
#'   library(mlr3pipelines)
#'   
#'   task = tsk("lung")
#'   part = partition(task)
#'   
#'   grlrn = ppl(
#'   "survtoregr_pv",
#'   learner = lrn("regr.lm"),
#'   tau = 500,
#'   predict_type = "survival",
#'   pv_test = "none",
#'   graph_learner = TRUE
#'   )
#'   grlrn$train(task, row_ids = part$train)
#'   pred = grlrn$predict(task, row_ids = part$test)
#'   pred  # crank and distr (survival probability at tau)
#'   
#'   # score prediction: ranking, and Brier score at tau
#'   pred$score(msr("surv.cindex"))
#'   pred$score(msr("surv.brier", times = 500, integrated = FALSE))
#' @export
pipeline_survtoregr_pv <- function(learner, tau, predict_type = "survival", pv_test = "none",
                                  response_trafo = NULL, graph_learner = FALSE) {
  # Checking arguments:
  mlr3::assert_learner(learner, task_type = "regr")
  checkmate::assertNumber(tau, lower = 0)
  checkmate::assertSubset(predict_type, c("survival", "rmst"))
  checkmate::assertSubset(pv_test, c("none", "influence"))
  checkmate::assertFunction(response_trafo, null.ok = TRUE)
  
  # Create graph instance:
  gr = mlr3pipelines::Graph$new()
  
  # Add nodes to graph:
  gr$add_pipeop(mlr3pipelines::po("trafotask_survregr_pv", tau = tau, predict_type = predict_type, pv_test = pv_test))
  gr$add_pipeop(mlr3pipelines::po("learner", learner))
  gr$add_pipeop(mlr3pipelines::po("nop"))
  gr$add_pipeop(mlr3pipelines::po("trafopred_regrsurv_pv", response_trafo = response_trafo))
  
  # Add edges between the nodes:
  gr$add_edge(src_id = "trafotask_survregr_pv", dst_id = learner$id, src_channel = "output", dst_channel = "input")
  gr$add_edge(src_id = learner$id, dst_id = "trafopred_regrsurv_pv", src_channel = "output", dst_channel = "input")
  gr$add_edge(src_id = "trafotask_survregr_pv", dst_id = "nop", src_channel = "data", dst_channel = "input")
  gr$add_edge(src_id = "nop", dst_id = "trafopred_regrsurv_pv", src_channel = "output", dst_channel = "data")
  
  create_grlrn(gr, graph_learner)
}

register_graph("survtoregr_pv", pipeline_survtoregr_pv)
