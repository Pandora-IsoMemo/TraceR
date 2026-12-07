test_that("capsule rename keeps operation reports attached to the renamed subtree", {
  renamed <- .tracer_plan_capsule_rename(app_network(), "Root.C1", "Renamed")
  expect_identical(renamed$path, "Root.Renamed")
  feedback <- .tracer_rebase_feedback_path(list(parent_path = "Root.C1.Deep"), "Root.C1", renamed$path)
  expect_identical(feedback$parent_path, "Root.Renamed.Deep")
  unrelated <- .tracer_rebase_feedback_path(list(parent_path = "Root.C10"), "Root.C1", renamed$path)
  expect_identical(unrelated$parent_path, "Root.C10")
  expect_null(.tracer_rebase_feedback_path(NULL, "Root.C1", "Root.X"))
})

test_that("collapse and deletion helpers report failures without aborting", {
  collapse <- .tracer_run_collapse(app_network(), "Root.C1")
  expect_true(collapse$result$success)
  expect_identical(collapse$parent, "Root")

  failed <- .tracer_run_collapse(app_network(), "Root.Missing")
  expect_false(failed$result$success)

  network <- app_network()
  pending <- list(network = network, plan = tracer_network_delete_plan(network, "Root.C1"))
  deletion <- .tracer_apply_capsule_deletion(network, pending)
  expect_true(deletion$ok)
  expect_false("Root.C1" %in% deletion$network$data$ID)

  changed <- add_tracer_capsule(network, "Root", "Other")
  expect_false(.tracer_apply_capsule_deletion(changed, pending)$ok)
})
