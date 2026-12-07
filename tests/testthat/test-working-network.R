test_that("save check separates blocking errors from warnings", {
  network <- app_network()
  expect_true(.tracer_save_check(network)$ok)

  network$data$Type[network$data$ID == "Root.N1"] <- ""
  expect_false(.tracer_save_check(network)$ok)

  dangling <- app_network()
  dangling$data$To[dangling$data$ID == "Root.E1"] <- "Root.Missing"
  check <- .tracer_save_check(dangling)
  expect_true(check$ok)
  expect_length(check$warnings, 1L)
})

test_that("reset target falls back to the nearest surviving ancestor", {
  expect_identical(.tracer_reset_target(app_network(), "Root.C1"), "Root.C1")
  expect_identical(.tracer_reset_target(app_network(), "Root.C1.Gone.Deeper"), "Root.C1")
  expect_identical(.tracer_reset_target(app_network(), "Root.Gone"), "Root")
})

test_that("replacement planning blocks errors except for sessions and asks for confirmation", {
  current <- app_network()
  invalid <- app_network()
  invalid$data$Type[1] <- ""

  expect_false(.tracer_plan_replacement(invalid, current, "example")$ok)
  expect_true(.tracer_plan_replacement(invalid, current, "session")$ok)
  expect_false(.tracer_plan_replacement(current, current, "example")$confirm)
  expect_true(.tracer_plan_replacement(current, current, "example", unsaved = TRUE)$confirm)

  other_schema <- createExampleTracerNetwork()
  names(other_schema$data)[ncol(other_schema$data)] <- "Another"
  plan <- .tracer_plan_replacement(other_schema, current, "example")
  expect_true(plan$confirm)
  expect_match(plan$replacement$notices, "optional columns will change")
})

test_that("replacement summary and target path follow the replacement content", {
  replacement <- list(
    network = app_network(), source = "signed_json",
    notices = character(), warnings = "Dangling", selected_path = "Root.Nope"
  )
  expect_identical(.tracer_replacement_path(replacement), "Root")
  summary <- .tracer_replacement_summary(replacement)
  expect_identical(summary$type, "warning")
  expect_true("Dangling" %in% summary$messages)
  expect_null(.tracer_replacement_summary(list(source = "example", notices = character(), warnings = character())))
})

test_that("replacements with duplicate or case-colliding capsule paths are rejected for every source", {
  current <- app_network()
  duplicated <- new_tracer_network(app_rows(c("Root.C1", "Root.c1"), c("capsule", "capsule")))
  for (source in c("network_zip", "example", "session")) {
    plan <- .tracer_plan_replacement(duplicated, current, source)
    expect_false(plan$ok)
    expect_match(plan$errors, "duplicate capsule paths")
  }
})
