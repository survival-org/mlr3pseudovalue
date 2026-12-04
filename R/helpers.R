create_grlrn = function(gr, graph_learner = FALSE) {
  if (graph_learner) gr = mlr3::as_learner(gr)
  gr
}