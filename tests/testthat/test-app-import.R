test_that("session restore plans distinguish unsupported, invalid and restorable sessions", {
  expect_identical(.tracer_plan_session_restore(list(data = list()))$status, "unsupported")
  expect_identical(
    .tracer_plan_session_restore(list(data = list(tracer_network = list(), selected_path = "Root")))$status,
    "invalid"
  )
  broken <- app_network()
  broken$data$Type[1] <- ""
  plan <- .tracer_plan_session_restore(list(
    data = list(tracer_network = broken, selected_path = "Root.C1")
  ))
  expect_identical(plan$status, "ok")
  expect_identical(plan$selected, "Root.C1")
  expect_true(length(plan$notices) > 0L)
  expect_identical(plan$inputs, list())
})

test_that("repairing a restored session combines rename, duplicate repair and collapse", {
  data <- rbind(app_network()$data, app_network()$data[1, , drop = FALSE])
  restored <- .tracer_plan_session_restore(list(
    data = list(tracer_network = new_tracer_network(data), selected_path = "Root")
  ))
  repaired <- rename_tracer_element(restored$network, "Root.N1", "Fixed", row = nrow(data))
  collapsed <- collapse_tracer_capsule(repaired, "Root.C1")
  expect_true(collapsed$success)
  expect_true("Root.C1_N1" %in% collapsed$network$data$ID)
})

test_that("level import planning builds a confirmable replacement", {
  json <- tracer_table_to_json(new_tracer_table(app_rows("Root.New", "node")))
  import <- .tracer_plan_level_import(app_network(), "Root.C1", json, NULL)
  expect_identical(import$replacement$source, "unsigned_json")
  expect_identical(import$replacement$selected_path, "Root.C1")
  expect_true("Root.C1.New" %in% import$replacement$network$data$ID)
  expect_error(
    .tracer_plan_level_import(app_network(), "Root.C1", list(nodes_df = 1), NULL),
    "Legacy graph JSON"
  )
})
