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

test_that("JSON subnetwork import planning validates and prepares capsule insertion", {
  json <- tracer_table_to_json(new_tracer_table(app_rows("Root.New", "node")))
  import <- .tracer_plan_json_subnetwork_import(app_network(), json, NULL)
  expect_identical(import$source, "unsigned_json")
  expect_true("Root.New" %in% import$network$data$ID)
  inserted <- .tracer_plan_capsule_import(app_network(), "Root.C1", "Imported", import$network)
  expect_true("Root.C1.Imported.New" %in% inserted$network$data$ID)
  expect_error(
    .tracer_plan_json_subnetwork_import(app_network(), list(nodes_df = 1), NULL),
    "Legacy graph JSON"
  )
})

test_that("imports offer removal of recoverable dangling edges but reject structural errors", {
  data <- app_rows(
    c("Root.N1", "Root.E1"), c("node", "edge"),
    from = c("", "Root.N1"), to = c("", "Root.Missing")
  )
  imported <- .tracer_plan_json_subnetwork_import(
    app_network(), tracer_table_to_json(new_tracer_table(data)), NULL
  )
  expect_identical(imported$network$data$ID, c("Root.N1", "Root.E1"))
  expect_identical(imported$removed_edges$id, "Root.E1")

  plan <- .tracer_network_import_repair_plan(new_tracer_network(data))
  expect_true(plan$ok)
  expect_identical(plan$removed_edges$id, "Root.E1")
  expect_identical(plan$network$data$ID, "Root.N1")

  invalid_ids <- app_rows(c("Root.Missing.Parent.N1"), "node")
  expect_error(
    .tracer_plan_json_subnetwork_import(
      app_network(), tracer_table_to_json(new_tracer_table(invalid_ids)), NULL
    ),
    "no unique parent capsule"
  )
})

test_that("import repair groups wrong-owner and capsule-descendant edges by record", {
  data <- app_rows(
    c("Root.N1", "Root.C1", "Root.C1.N1", "Root.C1.E1", "Root.E2"),
    c("node", "capsule", "node", "edge", "edge"),
    from = c("", "", "", "Root.N1", "Root.C1"),
    to = c("", "", "", "Root.C1.N1", "Root.C1.N1")
  )
  plan <- .tracer_network_import_repair_plan(new_tracer_network(data))
  expect_true(plan$ok)
  expect_setequal(plan$removed_edges$id, c("Root.C1.E1", "Root.E2"))
  expect_true(all(nzchar(plan$removed_edges$reason)))
  expect_equal(nrow(validate_tracer_network(plan$network)$errors), 0L)

  duplicated <- rbind(data, data[1L, , drop = FALSE])
  blocked <- .tracer_network_import_repair_plan(new_tracer_network(duplicated))
  expect_false(blocked$ok)
  expect_true(any(grepl("unique", blocked$errors)))
})

test_that("JSON edge repair requires confirmation and can be cancelled", {
  working <- shiny::reactiveVal(app_network())
  selected <- shiny::reactiveVal("Root.C1")
  original <- shiny::isolate(working())
  imported <- app_rows(
    c("Root.N1", "Root.E1"), c("node", "edge"),
    from = c("", "Root.N1"), to = c("", "Root.Missing")
  )
  upload <- shiny::reactiveVal(NULL)
  sidebar <- list(
    import_network = shiny::reactive(0L),
    network_zip_file = shiny::reactive(NULL),
    import_network_as_capsule = shiny::reactive(0L),
    import_capsule_id = shiny::reactive(""),
    generate_example = shiny::reactive(0L),
    empty_network = shiny::reactive(0L),
    uploaded_session = shiny::reactive(NULL)
  )

  shiny::testServer(
    mod_import_server,
    args = list(
      working_network = working,
      selected_path = selected,
      unsaved_changes = shiny::reactive(FALSE),
      install = function(network, path) {
        working(network)
        selected(path)
      },
      sidebar = sidebar,
      table_import = upload,
      public_key = NULL
    ),
    {
      json <- tracer_table_to_json(new_tracer_table(imported))
      upload(list(request_id = 1L, data = list(json), capsule_id = "Imported"))
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), original))

      session$setInputs(cancel_edge_repair = 1L)
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), original))

      upload(list(request_id = 2L, data = list(json), capsule_id = "Imported"))
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), original))
      session$setInputs(confirm_edge_repair = 1L)
      session$flushReact()

      expect_true("Root.C1.Imported.N1" %in% working()$data$ID)
      expect_false("Root.C1.Imported.E1" %in% working()$data$ID)
      expect_identical(selected(), "Root.C1")
    }
  )
})

test_that("an import edge with two missing endpoints is reported once with its reasons", {
  data <- app_rows(
    c("Root.N1", "Root.E1"), c("node", "edge"),
    from = c("", "Root.Gone1"), to = c("", "Root.Gone2")
  )
  plan <- .tracer_network_import_repair_plan(new_tracer_network(data))
  expect_true(plan$ok)
  expect_identical(plan$removed_edges$id, "Root.E1")
  expect_match(plan$removed_edges$reason, "unknown node or capsule ID")
  expect_identical(plan$network$data$ID, "Root.N1")
})

test_that("structural import errors are not mixed with unrelated edge-row messages", {
  data <- app_rows(c("Root.N1", "Root.N1"), c("node", "node"))
  plan <- .tracer_network_import_repair_plan(.tracer_network_from_data(data))
  expect_false(plan$ok)
  expect_false(any(grepl("must identify an edge row", plan$errors)))
})
