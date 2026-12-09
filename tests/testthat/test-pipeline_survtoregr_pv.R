test_that("pipeline runs without error", {
  mlr3misc::require_namespaces(c("mlr3", "mlr3pipelines", "mlr3learners"), quietly = TRUE)
  
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 50,
            graph_learner = TRUE)
  expect_no_error(grlrn$train(task, row_ids = part$train))
  expect_no_error(grlrn$predict(task, row_ids = part$test))
})

test_that("pipeline runs without error when pv_test is set to influence", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 50,
            pv_test = "influence",
            graph_learner = TRUE)
  expect_no_error(grlrn$train(task, row_ids = part$train))
  expect_no_error(grlrn$predict(task, row_ids = part$test))
})

test_that("pipeline returns a SurvPred object", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 50,
            graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  
  checkmate::expect_r6(grlrn_pred, "PredictionSurv")
}) 

test_that("pipeline prediction has expected length", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 50,
            graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  
  expect_equal(length(grlrn_pred$row_ids), length(part$test))
})

test_that("relevant metrics to evaluate pipeline prediction can be computed", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 50,
            graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  
  c_index = grlrn_pred$score(msr("surv.cindex"))
  
  expect_double(c_index, lower = 0, upper = 1)
})

test_that("right row_ids get carried over", {
  task = tsk("rats")
  part = partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
              learner = lrn("regr.lm"),
              tau = 50,
              graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  grlrn_pred_row_ids = grlrn_pred$row_ids
  
  task_test = task$clone()$filter(part$test)
  test_row_ids = task_test$row_ids
  
  expect_equal(grlrn_pred_row_ids, test_row_ids)
})

test_that("crank has the right sign", {
  task = tsk("rats")
  part = partition(task)
  
  grlrn_ipcw = mlr3pipelines::ppl("survtoclassif_IPCW",
              learner = lrn("classif.log_reg"),
              tau = 80,
              graph_learner = TRUE)
  grlrn_ipcw$train(task, row_ids = part$train)
  grlrn_ipcw_pred = grlrn_ipcw$predict(task, row_ids = part$test)
  ipcw_c_index = grlrn_ipcw_pred$score(msr("surv.cindex"))
  
  grlrn_pv = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 60,
            graph_learner = TRUE)
  grlrn_pv$train(task, row_ids = part$train)
  grlrn_pv_pred = grlrn_pv$predict(task, row_ids = part$test)
  pv_c_index = grlrn_pv_pred$score(msr("surv.cindex"))
  
  expect_lt(abs(pv_c_index - ipcw_c_index), abs((1 - pv_c_index) - ipcw_c_index))
})

test_that("error returns for predict_type = `rmst` and pv_test = `influence`", {
  task = tsk("rats")
  part = partition(task)
  task_train = task$clone()$filter(part$train)
  task_test = task$clone()$filter(part$test)
  
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
           learner = lrn("regr.lm"),
           tau = 60,
           predict_type = "rmst",
           pv_test = "influence",
           graph_learner = TRUE)
  
  expect_error(grlrn$train(task, row_ids = part$train),
    "pv_test = `influence` is currently only implemented for predict_type = `survival`"
  )
})

test_that("crank is the negative of the predicted pseudo-value", {
  task = tsk("lung")
  part = partition(task)
  
  po_pv = mlr3pipelines::po("trafotask_survregr_pv", tau = 365)
  task_regr_train = po_pv$train(list(task$clone()$filter(part$train)))[[1L]]
  out = po_pv$predict(list(task$clone()$filter(part$test)))
  
  learner = lrn("regr.lm")
  learner$train(task_regr_train)
  pred_regr = learner$predict(out[[1L]])
  
  po_surv = mlr3pipelines::po("trafopred_regrsurv_pv")
  pred_surv = po_surv$predict(list(pred = pred_regr, data = out[[2L]]))[[1L]]
  
  # a larger pseudo-value means a larger survival probability, hence a lower risk
  expect_equal(pred_surv$crank, -pred_regr$response)
})

test_that("distr is S(tau) and the Brier score at tau matches the IPCW formula", {
  task = tsk("rats")
  part = partition(task)
  tau = 80
  grlrn = mlr3pipelines::ppl("survtoregr_pv", learner = lrn("regr.lm"), tau = tau,
                             graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  pred = suppressWarnings(grlrn$predict(task, row_ids = part$test))

  expect_setequal(pred$predict_types, c("crank", "distr"))
  surv = pred$data$distr
  expect_equal(colnames(surv), as.character(tau))
  expect_true(all(surv >= 0 & surv <= 1))

  # Graf/Brier score at tau with the censoring distribution estimated on the train set
  truth_test = task$truth(part$test)
  truth_train = task$truth(part$train)
  cens = survival::survfit(survival::Surv(truth_train[, 1], 1 - truth_train[, 2]) ~ 1)
  G = stats::stepfun(cens$time, c(1, cens$surv))
  y = truth_test[, 1]
  d = truth_test[, 2]
  s = surv[, 1]
  by_hand = mean(ifelse(y <= tau & d == 1, s^2 / G(y),
                        ifelse(y > tau, (1 - s)^2 / G(tau), 0)))
  score = pred$score(msr("surv.brier", times = tau, integrated = FALSE),
                     task = task, train_set = part$train)
  expect_equal(unname(score), by_hand)
})

test_that("predictions outside the valid range are clipped with a warning", {
  po_surv = mlr3pipelines::po("trafopred_regrsurv_pv")
  pred_regr = mlr3::PredictionRegr$new(row_ids = 1:4, truth = rep(0, 4),
                                       response = c(-0.1, 0.5, 0.9, 1.2))
  data = list(row_ids = 1:4, times = c(5, 10, 15, 20), status = c(1, 0, 1, 0),
              tau = 12, predict_type = "survival")

  expect_warning(pred <- po_surv$predict(list(pred_regr, data))[[1L]],
                 "2 of 4 predicted survival probabilities were outside \\[0, 1\\]")
  expect_equal(pred$data$distr[, 1], c(0, 0.5, 0.9, 1))
  # the ranking uses the unclipped prediction, so the clipped values do not tie
  expect_equal(pred$crank, c(0.1, -0.5, -0.9, -1.2))

  # a transformation into [0, 1] is a no-op for the range check: no warning
  po_trafo = mlr3pipelines::po("trafopred_regrsurv_pv", response_trafo = stats::plogis)
  expect_no_warning(pred_trafo <- po_trafo$predict(list(pred_regr, data))[[1L]])
  expect_equal(pred_trafo$data$distr[, 1], stats::plogis(c(-0.1, 0.5, 0.9, 1.2)))
  expect_equal(pred_trafo$crank, pred$crank)

  # rmst: range [0, tau], returned as response
  data$predict_type = "rmst"
  pred_regr_rmst = mlr3::PredictionRegr$new(row_ids = 1:4, truth = rep(0, 4),
                                            response = c(3, 8, 11, 13))
  expect_warning(pred_rmst <- po_surv$predict(list(pred_regr_rmst, data))[[1L]],
                 "1 of 4 predicted restricted mean survival times were outside \\[0, 12\\]")
  expect_equal(pred_rmst$response, c(3, 8, 11, 12))
  expect_null(pred_rmst$data$distr)
})
