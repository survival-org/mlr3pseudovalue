test_that("pipeline runs without error", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  expect_no_error(grlrn$train(task, row_ids = part$train))
  expect_no_error(grlrn$predict(task, row_ids = part$test))
})

test_that("pipeline runs without error when pv_test is set to influence", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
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
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  
  expect_r6_class(grlrn_pred, "PredictionSurv")
}) 

test_that("pipeline prediction has expected length", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  
  expect_equal(length(grlrn$row_ids), length(part$test))
})

test_that("relevant metrics to evaluate pipeline prediction can be computed", {
  task <- tsk("lung")
  part <- partition(task)
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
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
  task_train = task$clone()$filter(part$train)
  task_test = task$clone()$filter(part$test)
  
  grlrn = mlr3pipelines::ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 80,
            graph_learner = TRUE)
  grlrn$train(task, row_ids = part$train)
  grlrn_pred = grlrn$predict(task, row_ids = part$test)
  new_c_index = grlrn_pred$score(msr("surv.cindex"))
  
  expect_numeric((new_c_index - 0.81), lower = 0, upper = 0)
})