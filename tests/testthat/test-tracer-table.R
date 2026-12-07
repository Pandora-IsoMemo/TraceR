make_test_table_data <- function(ids, types, from = rep("", length(ids)), to = rep("", length(ids))) {
  column_names <- c("ID", "Label", "Type", "From", "To", "Unique identifier", paste0("Optional ", 1:5))
  data <- as.data.frame(
    lapply(column_names, function(column) rep("", length(ids))),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  names(data) <- column_names
  data$ID <- ids
  data$Label <- rep("label", length(ids))
  data$Type <- types
  data$From <- from
  data$To <- to
  data
}

test_that("new_tracer_table creates the default empty schema", {
  table <- new_tracer_table()

  expect_s3_class(table, "tracer_table")
  expect_identical(names(table), "data")
  expect_equal(nrow(table$data), 0L)
  expect_equal(
    names(table$data),
    c("ID", "Label", "Type", "From", "To", "Unique identifier", paste0("Optional ", 1:5))
  )
  expect_true(all(vapply(table$data, is.character, logical(1))))
  expect_equal(nrow(validate_tracer_table(table)$errors), 0L)
})

test_that("new_tracer_table preserves custom column order and rejects malformed structure", {
  data <- new_tracer_table()$data
  data <- data[c("Optional 1", "ID", "Label", "Type", "From", "To", "Unique identifier", paste0("Optional ", 2:5))]
  data <- data[FALSE, , drop = FALSE]
  table <- new_tracer_table(data)
  expect_identical(names(table$data), names(data))

  expect_error(new_tracer_table(data[-2]), "Required column 'ID' is missing")
  data$ID <- integer()
  expect_error(new_tracer_table(data), "Column 'ID' must be character")
})

test_that("structural validation returns structured issues", {
  invalid <- structure(list(data = data.frame(ID = integer())), class = "tracer_table")

  result <- validate_tracer_table(invalid)

  expect_named(result, c("errors", "warnings"))
  expect_named(result$errors, c("row", "field", "message"))
  expect_gt(nrow(result$errors), 0L)
  expect_equal(nrow(result$warnings), 0L)
})

test_that("absolute IDs require a fixed Root and valid local components", {
  invalid_ids <- c(
    "N1", "root.N1", "Root.Root", "Root.bad__name",
    "Root._bad", "Root.bad_", "Root. bad", "Root.bad "
  )
  table <- new_tracer_table(make_test_table_data(invalid_ids, rep("node", length(invalid_ids))))

  result <- validate_tracer_table(table)

  expect_equal(length(unique(result$errors$row)), length(invalid_ids))
  expect_error(new_tracer_network(table$data), "Absolute IDs")
})

test_that("blank rows are permitted and populated rows require an ID and Type", {
  blank <- new_tracer_table(make_test_table_data("", ""))
  blank$data[] <- ""
  expect_equal(nrow(validate_tracer_table(blank)$errors), 0L)

  missing_id <- make_test_table_data("", "node")
  expect_true(any(validate_tracer_table(new_tracer_table(missing_id))$errors$field == "ID"))

  missing_type <- make_test_table_data("Root.N1", "")
  expect_true(any(validate_tracer_table(new_tracer_table(missing_type))$errors$field == "Type"))
})

test_that("absolute IDs are unique using Unicode normalization and case folding", {
  duplicate_ids <- c("Root.Node", "Root.node", paste0("Root.e", intToUtf8(769)), "Root.é")
  data <- make_test_table_data(duplicate_ids, rep("node", length(duplicate_ids)))

  result <- validate_tracer_table(new_tracer_table(data))

  expect_equal(nrow(result$errors), 4L)
  expect_true(all(grepl("unique without regard to case", result$errors$message)))
})

test_that("edge references require absolute IDs and unresolved targets warn", {
  data <- make_test_table_data(
    ids = c("Root.N1", "Root.N2", "Root.E1", "Root.E2"),
    types = c("node", "node", "edge", "edge"),
    from = c("", "", "Root.N1", "Root.Missing"),
    to = c("", "", "Root.N2", "Root.N1")
  )
  result <- validate_tracer_table(new_tracer_table(data))

  expect_equal(nrow(result$errors), 0L)
  expect_true(any(result$warnings$row == 4L & result$warnings$field == "From"))

  data$From[3] <- "N1"
  expect_true(any(grepl("invalid absolute reference", validate_tracer_table(new_tracer_table(data))$errors$message)))
})

test_that("edges cannot reference other edges", {
  data <- make_test_table_data(
    ids = c("Root.N1", "Root.E1", "Root.E2"),
    types = c("node", "edge", "edge"),
    from = c("", "Root.N1", "Root.N1"),
    to = c("", "Root.E2", "Root.N1")
  )
  result <- validate_tracer_table(new_tracer_table(data))

  expect_true(any(grepl("references edge ID 'Root.E2'", result$errors$message, fixed = TRUE)))
})

test_that("example network table remains deterministic, valid, and graph-compatible", {
  table <- createExampleTracerTable()
  data <- table$data

  expect_identical(table, createExampleTracerTable())
  expect_true(all(startsWith(data$ID, "Root.")))
  expect_equal(sum(data$Type == "node"), 5L)
  expect_equal(sum(data$Type == "capsule"), 1L)
  expect_equal(sum(data$Type == "edge"), 5L)
  expect_equal(nrow(validate_tracer_table(table)$errors), 0L)

  graph_tables <- as.graph_tables(table)
  expect_equal(nrow(graph_tables$nodes), 6L)
  expect_equal(nrow(graph_tables$edges), 5L)
})
