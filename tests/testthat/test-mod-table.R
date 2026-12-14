test_that("the table module edits canonical rows through the selected projection", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root")
    ),
    {
      session$setInputs(table_cell_edit = list(row = 1L, col = 3L, value = "Updated label"))
      session$flushReact()
      expect_identical(
        working()$data$Label[match("Root.N1", working()$data$ID)],
        "Updated label"
      )

      session$setInputs(table_cell_edit = list(row = 1L, col = 1L, value = "Renamed"))
      session$flushReact()
      expect_true("Root.Renamed" %in% working()$data$ID)
      expect_identical(
        working()$data$From[working()$data$ID == "Root.E1"],
        "Root.Renamed"
      )
    }
  )
})

test_that("adding a row requires a local ID before a canonical record is added", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root")
    ),
    {
      session$setInputs(add_row = 1L)
      session$flushReact()
      expect_equal(nrow(working()$data), 24L)

      session$setInputs(table_cell_edit = list(row = 17L, col = 3L, value = "Premature"))
      session$flushReact()
      expect_equal(nrow(working()$data), 24L)

      session$setInputs(table_cell_edit = list(row = 17L, col = 1L, value = "Draft"))
      session$flushReact()
      expect_equal(nrow(working()$data), 24L)

      session$setInputs(table_cell_edit = list(row = 17L, col = 4L, value = "node"))
      session$flushReact()
      expect_equal(nrow(working()$data), 25L)
      expect_identical(working()$data$ID[25], "Root.Draft")
    }
  )
})

test_that("new cross-level edge creation is staged until confirmed", {
  data <- app_rows(
    c("Root.N1", "Root.N3", "Root.C1", "Root.C1.N1", "Root.C1.N2", "Root.C1.E5"),
    c("node", "node", "capsule", "node", "node", "edge"),
    from = c("", "", "", "", "", "Root.C1.N1"),
    to = c("", "", "", "", "", "Root.C1.N2")
  )
  working <- shiny::reactiveVal(new_tracer_network(data))
  original <- shiny::isolate(working())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root.C1")
    ),
    {
      session$setInputs(add_row = 1L)
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 4L, col = 1L, value = "E6"))
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 4L, col = 4L, value = "edge"))
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 4L, col = 5L, value = "Root.C1.N1"))
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 4L, col = 6L, value = "Root.N3"))
      session$flushReact()

      expect_true(tracer_network_data_identical(working(), original))
      session$setInputs(cancel_edge_operation = 1L)
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), original))
    }
  )
})

test_that("editing an edge endpoint confirms an owner move and keeps navigation", {
  data <- app_rows(
    c("Root.N1", "Root.N3", "Root.C1", "Root.C1.N1", "Root.C1.N2", "Root.C1.E5"),
    c("node", "node", "capsule", "node", "node", "edge"),
    from = c("", "", "", "", "", "Root.C1.N1"),
    to = c("", "", "", "", "", "Root.C1.N2")
  )
  working <- shiny::reactiveVal(new_tracer_network(data))
  original <- shiny::isolate(working())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root.C1")
    ),
    {
      session$setInputs(table_cell_edit = list(row = 3L, col = 6L, value = "Root.N3"))
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), original))

      session$setInputs(confirm_edge_operation = 1L)
      session$flushReact()
      expect_true("Root.E5" %in% working()$data$ID)
      expect_identical(
        working()$data$From[working()$data$ID == "Root.E5"],
        "Root.C1.N1"
      )
      expect_identical(
        working()$data$To[working()$data$ID == "Root.E5"],
        "Root.N3"
      )
    }
  )
})

test_that("deleting a selected node waits for confirmation and removes affected edges", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())
  original <- shiny::isolate(working())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root")
    ),
    {
      session$setInputs(table_rows_selected = 1L, delete_row = 1L)
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), original))

      session$setInputs(confirm_delete = 1L)
      session$flushReact()
      expect_false("Root.N1" %in% working()$data$ID)
      expect_false(any(working()$data$From == "Root.N1" | working()$data$To == "Root.N1"))
    }
  )
})

test_that("optional column renaming updates the shared canonical schema", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root")
    ),
    {
      session$setInputs(optional_column = "Optional 1", optional_column_name = "Creator")
      session$setInputs(rename_optional_column = 1L)
      session$flushReact()
      expect_true("Creator" %in% names(working()$data))
      expect_false("Optional 1" %in% names(working()$data))
    }
  )
})

test_that("renaming an optional column keeps an existing draft row renderable", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root")
    ),
    {
      session$setInputs(add_row = 1L)
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 17L, col = 3L, value = "Premature"))
      session$flushReact()

      session$setInputs(optional_column = "Optional 1", optional_column_name = "Creator")
      session$setInputs(rename_optional_column = 1L)
      session$flushReact()

      view <- table_view()
      expect_true("Creator" %in% names(view))
      expect_false("Optional 1" %in% names(view))
      expect_equal(nrow(view), 17L)
    }
  )
})

test_that("table exports retain filtered ordering and canonical absolute columns", {
  data <- app_rows(
    c("Root.N1", "Root.N2", "Root.C1", "Root.C1.N1", "Root.E1"),
    c("node", "node", "capsule", "node", "edge"),
    from = c("", "", "", "", "Root.N1"),
    to = c("", "", "", "", "Root.C1.N1")
  )
  network <- new_tracer_network(data)

  exported <- .tracer_table_export_data(network, "Root", c(5L, 2L, 1L))

  expect_identical(exported$ID, c("Root.E1", "Root.N2", "Root.N1"))
  expect_identical(exported$From[[1L]], "Root.N1")
  expect_identical(exported$To[[1L]], "Root.C1.N1")
  expect_error(.tracer_table_export_data(network, "Root.C1", 1L), "selected hierarchy level")
})

test_that("optional columns named after editor fields remain editable metadata", {
  data <- createExampleTracerNetwork()$data
  optional_columns <- match(paste0("Optional ", 1:5), names(data))
  names(data)[optional_columns] <- c("Local ID", "Path", ".tracer_row", "Optional 4", "Optional 5")
  working <- shiny::reactiveVal(new_tracer_network(data))
  original_id <- data$ID[[1L]]

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working,
      selected_path = shiny::reactive("Root")
    ),
    {
      session$setInputs(table_cell_edit = list(row = 1L, col = 8L, value = "Local ID metadata"))
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 1L, col = 9L, value = "Path metadata"))
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 1L, col = 10L, value = "Row metadata"))
      session$flushReact()

      row <- match(original_id, working()$data$ID)
      expect_false(is.na(row))
      expect_identical(working()$data$`Local ID`[[row]], "Local ID metadata")
      expect_identical(working()$data$Path[[row]], "Path metadata")
      expect_identical(working()$data$.tracer_row[[row]], "Row metadata")
    }
  )
})

test_that("navigating to another capsule discards the draft row", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())
  path <- shiny::reactiveVal("Root")

  shiny::testServer(
    mod_table_server,
    args = list(current_network = working, selected_path = path),
    {
      session$setInputs(add_row = 1L)
      session$flushReact()
      session$setInputs(table_cell_edit = list(row = 17L, col = 1L, value = "Draft"))
      session$flushReact()
      expect_equal(nrow(table_view()), 17L)

      path("Root.C1")
      session$flushReact()
      expect_equal(nrow(working()$data), 24L)
      expect_false(any(table_view()[[ncol(table_view())]] %in% NA_integer_))
    }
  )
})

test_that("a staged edge move is refused when the network changed before confirmation", {
  data <- app_rows(
    c("Root.N1", "Root.N3", "Root.C1", "Root.C1.N1", "Root.C1.N2", "Root.C1.E5"),
    c("node", "node", "capsule", "node", "node", "edge"),
    from = c("", "", "", "", "", "Root.C1.N1"),
    to = c("", "", "", "", "", "Root.C1.N2")
  )
  working <- shiny::reactiveVal(new_tracer_network(data))

  shiny::testServer(
    mod_table_server,
    args = list(current_network = working, selected_path = shiny::reactive("Root.C1")),
    {
      session$setInputs(table_cell_edit = list(row = 3L, col = 6L, value = "Root.N3"))
      session$flushReact()
      changed <- rename_tracer_element(working(), "Root.N1", "Other")
      working(changed)
      session$flushReact()

      session$setInputs(confirm_edge_operation = 1L)
      session$flushReact()
      expect_true(tracer_network_data_identical(working(), changed))
      expect_identical(working()$data$To[working()$data$ID == "Root.C1.E5"], "Root.C1.N2")
    }
  )
})

test_that("a blank pending row does not follow navigation to another capsule", {
  working <- shiny::reactiveVal(createExampleTracerNetwork())
  path <- shiny::reactiveVal("Root")

  shiny::testServer(
    mod_table_server,
    args = list(current_network = working, selected_path = path),
    {
      session$setInputs(add_row = 1L)
      session$flushReact()
      expect_true(anyNA(table_view()[[ncol(table_view())]]))

      path("Root.C1")
      session$flushReact()
      expect_false(anyNA(table_view()[[ncol(table_view())]]))
    }
  )
})

test_that("same-path network replacement clears drafts with either schema", {
  for (rename_column in c(FALSE, TRUE)) {
    original <- new_tracer_network(app_rows("Root.N1", "node"))
    working <- shiny::reactiveVal(original)
    replaced <- shiny::reactiveVal(0L)

    shiny::testServer(
      mod_table_server,
      args = list(
        current_network = working, selected_path = shiny::reactive("Root"),
        network_replaced = replaced
      ),
      {
        session$setInputs(add_row = 1L)
        session$flushReact()
        session$setInputs(table_cell_edit = list(row = 2L, col = 1L, value = "Draft"))
        session$flushReact()
        expect_identical(draft_row()$data$ID, "Root.Draft")

        replacement <- original
        if (rename_column) {
          names(replacement$data)[names(replacement$data) == "Optional 1"] <- "Creator"
        }
        working(replacement)
        replaced(1L)
        session$flushReact()

        expect_null(draft_row())
        expect_false(pending_add())
        expect_equal(nrow(table_view()), 1L)
        expect_false(anyNA(table_view()[[ncol(table_view())]]))
        session$setInputs(table_cell_edit = list(row = 2L, col = 4L, value = "node"))
        session$flushReact()
        expect_true(tracer_network_data_identical(working(), replacement))
      }
    )
  }
})

test_that("network replacement clears a pending blank row", {
  working <- shiny::reactiveVal(new_tracer_network(app_rows("Root.N1", "node")))
  replaced <- shiny::reactiveVal(0L)

  shiny::testServer(
    mod_table_server,
    args = list(
      current_network = working, selected_path = shiny::reactive("Root"),
      network_replaced = replaced
    ),
    {
      session$setInputs(add_row = 1L)
      session$flushReact()
      expect_true(pending_add())
      expect_null(draft_row())

      replaced(1L)
      session$flushReact()
      expect_false(pending_add())
      expect_equal(nrow(table_view()), 1L)
    }
  )
})
