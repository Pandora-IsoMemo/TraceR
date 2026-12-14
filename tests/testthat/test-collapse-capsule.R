collapse_network_fixture <- function(collision = FALSE, empty_child = FALSE) {
  root_ids <- c("Root.N1", "Root.C1", "Root.E1")
  root_types <- c("node", "capsule", "edge")
  root_from <- c("", "", "Root.N1")
  root_to <- c("", "", "Root.C1")
  if (collision) {
    root_ids <- c(root_ids, "Root.C1_N1")
    root_types <- c(root_types, "node")
    root_from <- c(root_from, "")
    root_to <- c(root_to, "")
  }
  root <- as.data.frame(
    lapply(new_tracer_table()$data, function(column) rep("", length(root_ids))),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  root$ID <- root_ids
  root$Type <- root_types
  root$From <- root_from
  root$To <- root_to

  child <- if (empty_child) {
    new_tracer_table()$data[FALSE, , drop = FALSE]
  } else {
    ids <- c(
      "Root.C1.N1", "Root.C1.N2", "Root.C1.E1",
      "Root.C1.C2", "Root.C1.C2.N3"
    )
    types <- c("node", "node", "edge", "capsule", "node")
    child <- as.data.frame(
      lapply(new_tracer_table()$data, function(column) rep("", length(ids))),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    child$ID <- ids
    child$Type <- types
    child$From <- c("", "", "Root.C1.N1", "", "")
    child$To <- c("", "", "Root.C1.N2", "", "")
    child
  }
  new_tracer_network(rbind(root, child))
}

test_that("collapse promotes contents and removes boundary edges", {
  network <- collapse_network_fixture()

  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_true(result$success)
  expect_true(all(c("Root.C1_N1", "Root.C1_N2", "Root.C1_E1", "Root.C1_C2") %in%
    result$network$data$ID))
  expect_identical(result$network$data$From[result$network$data$ID == "Root.C1_E1"], "Root.C1_N1")
  expect_identical(result$network$data$To[result$network$data$ID == "Root.C1_E1"], "Root.C1_N2")
  expect_false("Root.C1" %in% result$network$data$ID)
  expect_false("Root.E1" %in% result$network$data$ID)
  expect_identical(result$removed_edges$id, "Root.E1")
  expect_true("Root.C1_C2.N3" %in% result$network$data$ID)
  expect_equal(nrow(validate_tracer_network(result$network)$errors), 0L)
})

test_that("collapse reports empty results and handles empty capsules", {
  result <- collapse_tracer_capsule(collapse_network_fixture(empty_child = TRUE), "Root.C1")

  expect_true(result$success)
  expect_identical(result$promoted_ids$old_id, character())
  expect_identical(result$removed_edges$id, "Root.E1")
  expect_false("Root.C1" %in% result$network$data$ID)
})

test_that("collapse is atomic when promoted IDs collide", {
  network <- collapse_network_fixture(collision = TRUE)
  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_false(result$success)
  expect_null(result$network)
  expect_true(any(grepl("unique", result$issues$message)))
  expect_true("Root.C1" %in% network$data$ID)
})

test_that("collapse rejects networks with content errors", {
  network <- collapse_network_fixture()
  network$data$From[network$data$ID == "Root.C1.E1"] <- ""

  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_false(result$success)
  expect_null(result$network)
  expect_match(paste(result$issues$message, collapse = "\n"), "content errors")
  expect_true("Root.C1" %in% network$data$ID)
})

test_that("collapse rejects unresolved endpoints inside the removed capsule", {
  network <- collapse_network_fixture()
  network$data$To[network$data$ID == "Root.C1.E1"] <- "Root.C1.Missing"

  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_false(result$success)
  expect_null(result$network)
  expect_match(paste(result$issues$message, collapse = "\n"), "Root.C1.Missing")
  expect_match(paste(result$issues$message, collapse = "\n"), "unresolved internal endpoint")
  expect_true("Root.C1" %in% network$data$ID)
})

test_that("collapse checks unresolved endpoints in nested descendant edges", {
  network <- collapse_network_fixture()
  nested_edge <- network$data[1L, , drop = FALSE]
  nested_edge[] <- ""
  nested_edge$ID <- "Root.C1.C2.E1"
  nested_edge$Type <- "edge"
  nested_edge$From <- "Root.C1.C2.N3"
  nested_edge$To <- "Root.C1.C2.Missing"
  network$data <- rbind(network$data, nested_edge)

  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_false(result$success)
  expect_null(result$network)
  expect_match(paste(result$issues$message, collapse = "\n"), "Root.C1.C2.Missing")
})

test_that("generated collapse IDs with underscores are accepted", {
  network <- collapse_network_fixture()
  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_true(result$success)
  expect_true(all(grepl("_", result$promoted_ids$new_id, fixed = TRUE)))
})

test_that("collapse rejects promoted IDs that would resolve dangling references", {
  network <- collapse_network_fixture()
  dangling <- network$data[network$data$ID == "Root.E1", , drop = FALSE]
  dangling$ID <- "Root.E2"
  dangling$To <- "Root.C1_N1"
  network <- new_tracer_network(rbind(network$data, dangling))

  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_false(result$success)
  expect_null(result$network)
  expect_match(paste(result$issues$message, collapse = "\n"), "Root.C1_N1")
  expect_true("Root.C1" %in% network$data$ID)
})

test_that("collapse removes cross-level capsule links and reports reowned edges", {
  network <- collapse_network_fixture()
  add_rows <- function(ids, types, from, to) {
    rows <- network$data[rep(1L, length(ids)), , drop = FALSE]
    rows[] <- ""
    rows$ID <- ids
    rows$Type <- types
    rows$From <- from
    rows$To <- to
    rows
  }
  network <- new_tracer_network(rbind(
    network$data,
    add_rows(
      c("Root.C1.C2.N4", "Root.C1.C2.E2", "Root.C1.E2", "Root.E2", "Root.E3"),
      c("node", "edge", "edge", "edge", "edge"),
      c("", "Root.C1.C2.N3", "Root.C1.N1", "Root.N1", "Root.N1"),
      c("", "Root.C1.C2.N4", "Root.C1.C2.N3", "Root.C1.C2.N3", "Root.C1.C2")
    )
  ))

  result <- collapse_tracer_capsule(network, "Root.C1.C2")

  expect_true(result$success)
  expect_false("Root.E3" %in% result$network$data$ID)
  expect_false("Root.C1.C2" %in% result$network$data$ID)
  expect_identical(
    result$network$data$To[result$network$data$ID == "Root.E2"],
    "Root.C1.C2_N3"
  )
  expect_true("Root.C1.C2_E2" %in% result$network$data$ID)
  expect_true(any(result$updated_edges$old_id == "Root.C1.C2.E2" &
    result$updated_edges$new_id == "Root.C1.C2_E2"))
  expect_true("Root.E3" %in% result$removed_edges$id)
  expect_equal(nrow(validate_tracer_network(result$network)$errors), 0L)
})
