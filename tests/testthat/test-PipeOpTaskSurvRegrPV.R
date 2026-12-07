test_that("pv_influence give same results as pseudo function", {
  task = tsk("rats")
  part = partition(task)
  task_train = task$clone()$filter(part$train)
  
  po = PipeOpTaskSurvRegrPV$new()
  po$param_set$set_values(tau = 40)
  po$train(list(task_train))
  
  tau = po$state$tau
  pv_influence = po$state$pv_influence
  
  d = data.frame(time = task_train$times(), status = task_train$status())
  fit = do.call(survival::survfit,
                list(formula = survival::Surv(time, status) ~ 1, data = d))
  
  expect_equal(pv_influence(task_train$times(), task_train$status()),
               unname(survival::pseudo(fit, times = tau, type = "survival")))
})

test_that("pv_influence reproduces pseudo() with tau on an event time", {
  task = tsk("lung")
  
  po = PipeOpTaskSurvRegrPV$new()
  po$param_set$set_values(tau = 305, pv_test = "influence")
  po$train(list(task))
  
  d = data.frame(time = task$times(), status = task$status())
  fit = do.call(survival::survfit,
                list(formula = survival::Surv(time, status) ~ 1, data = d))
  
  expect_equal(po$state$pv_influence(task$times(), task$status()),
               unname(survival::pseudo(fit, times = 305, type = "survival")))
})

test_that("pv_influence returns one value per observation", {
  task = tsk("lung")
  
  po = PipeOpTaskSurvRegrPV$new()
  po$param_set$set_values(tau = 365, pv_test = "influence")
  po$train(list(task))
  
  expect_length(po$state$pv_influence(455, 1), 1L)
  expect_length(po$state$pv_influence(c(455, 310, 11), c(1, 1, 0)), 3L)
})

test_that("pv_influence scores event times outside the training grid as events", {
  task = tsk("lung")
  part = partition(task, ratio = 0.7)
  
  po = PipeOpTaskSurvRegrPV$new()
  po$param_set$set_values(tau = 365, pv_test = "influence")
  po$train(list(task$clone()$filter(part$train)))
  pv_influence = po$state$pv_influence
  
  # a time that is not an event time of the training fit
  t_grid = sort(unique(task$clone()$filter(part$train)$times()))
  t_off = setdiff(seq(min(t_grid) + 1, 365), t_grid)[1L]
  
  # an event and a censoring at the same time must not get the same pseudo-value
  expect_false(isTRUE(all.equal(pv_influence(t_off, 1), pv_influence(t_off, 0))))
  # and the event must score below the curve, the censoring above it
  expect_lt(pv_influence(t_off, 1), po$state$km)
  expect_gt(pv_influence(t_off, 0), po$state$km)
})

test_that("the stored influence function does not carry the training data", {
  task = tsk("lung")
  
  po = PipeOpTaskSurvRegrPV$new()
  po$param_set$set_values(tau = 365, pv_test = "influence")
  po$train(list(task))
  
  env_objects = ls(environment(po$state$pv_influence))
  expect_false(any(c("task", "data", "backend_data", "input") %in% env_objects))
})
