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
      expect_equal(nrow(working()$data), 16L)

      session$setInputs(table_cell_edit = list(row = 12L, col = 3L, value = "Premature"))
      session$flushReact()
      expect_equal(nrow(working()$data), 16L)

      session$setInputs(table_cell_edit = list(row = 12L, col = 1L, value = "Draft"))
      session$flushReact()
      expect_equal(nrow(working()$data), 17L)
      expect_identical(working()$data$ID[17], "Root.Draft")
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
