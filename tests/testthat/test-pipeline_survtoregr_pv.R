test_that("pipeline runs without error" {
  task <- tsk("lung")
  part <- partition(task)
  pip = ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  expect_no_error(pip$train(task, row_ids = part$train))
  expect_no_error(pip$predict(task, row_ids = part$test))
})

test_that("pipeline runs without error when pv_test is set to influence" {
  task <- tsk("lung")
  part <- partition("task")
  pip = ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            pv_test = "influence",
            graph_learner = TRUE)
  expect_no_error(pip$train(task, row_ids = part$train))
  expect_no_error(pip$predict(task, row_ids = part$test))
})

test_that("pipeline returns a SurvPred object", {
  task <- tsk("lung")
  part <- partition(task)
  pip = ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  pip$train(task, row_ids = part$train)
  p = pip$predict(task, row_ids = part$test)
  
  expect_r6_class(p, "PredictionSurv")
}) 

test_that("pipeline prediction is expected length", {
  task <- tsk("lung")
  part <- partition(task)
  pip = ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  pip$train(task, row_ids = part$train)
  p = pip$predict(task, row_ids = part$test)
  
  expect_equal(length(p$row_ids), length(part$test))
})

test_that("relevant metrics to evaluate pipeline prediction can be computed", {
  task <- tsk("lung")
  part <- partition(task)
  pip = ppl("survtoregr_pv",
            learner = lrn("regr.gam"),
            tau = 50,
            graph_learner = TRUE)
  pip$train(task, row_ids = part$train)
  p = pip$predict(task, row_ids = part$test)
  
  c = p$score(msr("surv.cindex"))
  
  expect_double(c, lower = 0, upper = 1)
})

test_that("crank has the right sign", {
  task = tsk("rats")
  part = partition(task)
  
  cox_ph = lrn("surv.coxph")
  cox_ph$train(task, row_ids = part$train)
  cox_pred = cox_ph$predict(task, row_ids = part$test)
  cox_c_index = cox_pred$score(msr("surv.cindex"))
  
  pip = ppl("survtoregr_pv",
            learner = lrn("regr.lm"),
            tau = 50,
            graph_learner = TRUE)
  pip$train(task, row_ids = part$train)
  p = pip$predict(task, row_ids = part$test)
  pip_c_index = p$score(msr("surv.cindex"))
  
  expect_gt(cor(cox_c_index, pip_c_index, method = "spearman"), 0.5)
})