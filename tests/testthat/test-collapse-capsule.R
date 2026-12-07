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

test_that("generated collapse IDs with underscores are accepted", {
  network <- collapse_network_fixture()
  result <- collapse_tracer_capsule(network, "Root.C1")

  expect_true(result$success)
  expect_true(all(grepl("_", result$promoted_ids$new_id, fixed = TRUE)))
})
