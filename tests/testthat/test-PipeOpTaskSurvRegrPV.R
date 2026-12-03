test_that("pv_influence give same results as pseudo function", {
  task = tsk("rats")
  part = partition(task)
  task_train = task$clone()$filter(part$train)
  
  po = PipeOpTaskSurvRegrPV$new()
  po$param_set$set_values(tau = 40)
  po$train(list(task_train))
  
  tau = po$state$tau
  pv_influence = po$state$pv_influence
  influence_pv = pv_influence(task_train$times(), task_train$status())
  
  d = data.frame(time = task_train$times(), status = task_train$status())
  surv_fit = do.call(survival::survfit,
                     list(formula = survival::Surv(time, status) ~ 1, data = d))
  survival_pv = survival::pseudo(surv_fit, times = tau, type = "survival")
  diff_pv = surv_fit - survival_pv
  
  expect_numeric(diff_pv, lower = 0, upper = 0)
})

