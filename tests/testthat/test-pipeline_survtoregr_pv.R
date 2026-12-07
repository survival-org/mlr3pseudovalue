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
  
  expect_numeric(grlrn_pred_row_ids - test_row_ids, lower = 0, upper = 0)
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