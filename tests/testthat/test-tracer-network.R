canonical_test_rows <- function(ids, types, from = rep("", length(ids)), to = rep("", length(ids))) {
  data <- as.data.frame(
    lapply(new_tracer_table()$data, function(column) rep("", length(ids))),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  data$ID <- ids
  data$Type <- types
  data$From <- from
  data$To <- to
  data
}

canonical_test_network <- function() {
  data <- canonical_test_rows(
    c("Root.N1", "Root.N2", "Root.E1", "Root.C1", "Root.C1.N1", "Root.C1.E1"),
    c("node", "node", "edge", "capsule", "node", "edge"),
    from = c("", "", "Root.N1", "", "", "Root.C1.N1"),
    to = c("", "", "Root.N2", "", "", "Root.C1.N1")
  )
  new_tracer_network(data)
}

test_that("a tracer_network contains one canonical table with absolute IDs", {
  network <- createExampleTracerNetwork()

  expect_identical(names(network), "data")
  expect_true(all(startsWith(network$data$ID, "Root.")))
  expect_identical(tracer_network_paths(network), c("Root", "Root.C1", "Root.C1.C2"))
  expect_equal(nrow(get_tracer_table(network, "Root")$data), 16L)
  expect_equal(nrow(get_tracer_table(network, "Root.C1")$data), 7L)
  expect_equal(nrow(validate_tracer_network(network)$errors), 0L)
})

test_that("capsule paths, projections, and renames derive from canonical IDs", {
  network <- canonical_test_network()
  expect_equal(
    nrow(get_tracer_table(network, "Root.c1")$data),
    nrow(get_tracer_table(network, "Root.C1")$data)
  )
  nested <- add_tracer_capsule(network, "Root.c1", "Nested")

  expect_true("Root.C1.Nested" %in% tracer_network_paths(nested))
  expect_true(tracer_network_data_identical(
    network,
    set_tracer_table(network, "Root.c1", get_tracer_table(network, "Root.C1"))
  ))
  expect_error(add_tracer_capsule(nested, "Root", "Root"), "'Root' is reserved")
  expect_error(add_tracer_capsule(nested, "Root.C1", "bad.name"), "cannot contain")

  renamed <- rename_tracer_capsule(nested, "Root.C1", "Renamed")
  expect_true("Root.Renamed.Nested" %in% tracer_network_paths(renamed))
  expect_true(all(grepl("^Root\\.Renamed", get_tracer_table(renamed, "Root.Renamed")$data$ID)))
})

test_that("network validation allows valid cross-level references and rejects invalid ownership", {
  network <- canonical_test_network()
  data <- rbind(network$data, network$data[1, , drop = FALSE])
  duplicate <- new_tracer_network(data)
  expect_true(any(grepl("unique without regard to case", validate_tracer_network(duplicate)$errors$message)))

  cross_level <- network
  edge <- which(cross_level$data$ID == "Root.E1")
  cross_level$data$To[edge] <- "Root.C1.N1"
  expect_equal(nrow(validate_tracer_network(cross_level)$errors), 0L)

  unresolved <- network
  unresolved$data$To[edge] <- "Root.Missing"
  expect_true(any(grepl("unknown node or capsule ID", validate_tracer_network(unresolved)$warnings$message)))

  wrong_owner <- cross_level
  wrong_owner$data$ID[edge] <- "Root.C1.E1"
  expect_true(any(grepl("endpoints require owner 'Root'", validate_tracer_network(wrong_owner)$errors$message)))
})

test_that("edge ownership uses complete hierarchy components and actual endpoint owners", {
  expect_identical(.tracer_network_lca("Root.C1", "Root.C10"), "Root")
  expect_identical(.tracer_network_lca("Root.C1.C2", "Root.C1.C3"), "Root.C1")
  expect_identical(.tracer_network_lca("Root.C3.C2", "Root.C3"), "Root.C3")

  data <- canonical_test_rows(
    c(
      "Root.N1", "Root.N2", "Root.N3", "Root.C1", "Root.C1.N1",
      "Root.C1.C2", "Root.C1.C2.N1", "Root.C2", "Root.C2.N2",
      "Root.E1", "Root.C1.E2"
    ),
    c("node", "node", "node", "capsule", "node", "capsule", "node",
      "capsule", "node", "edge", "edge"),
    from = c("", "", "", "", "", "", "", "", "", "Root.N1", "Root.C1.N1"),
    to = c("", "", "", "", "", "", "", "", "", "Root.C1.N1", "Root.C1.C2.N1")
  )
  validation <- validate_tracer_network(new_tracer_network(data))
  expect_equal(nrow(validation$errors), 0L)
  expect_identical(
    .tracer_network_edge_owner(new_tracer_network(data), "Root.C1.N1", "Root.C1.C2.N1")$owner,
    "Root.C1"
  )
})

test_that("capsules cannot connect to their descendants in either direction", {
  data <- canonical_test_rows(
    c("Root.C1", "Root.C1.C2", "Root.C1.C2.N1", "Root.E1", "Root.E2"),
    c("capsule", "capsule", "node", "edge", "edge"),
    from = c("", "", "", "Root.C1", "Root.C1.C2.N1"),
    to = c("", "", "", "Root.C1.C2.N1", "Root.C1")
  )
  result <- validate_tracer_network(new_tracer_network(data))
  expect_true(any(grepl("cannot connect a capsule to one of its descendants", result$errors$message)))
})

test_that("edge endpoint edits and creation calculate owners and reject ID conflicts", {
  data <- canonical_test_rows(
    c("Root.N1", "Root.N3", "Root.C1", "Root.C1.N1", "Root.C1.N2", "Root.C1.E5"),
    c("node", "node", "capsule", "node", "node", "edge"),
    from = c("", "", "", "", "", "Root.C1.N1"),
    to = c("", "", "", "", "", "Root.C1.N2")
  )
  network <- new_tracer_network(data)
  moved <- .tracer_plan_edge_update(
    network, match("Root.C1.E5", data$ID), "Root.C1.N1", "Root.N3"
  )
  expect_identical(moved$id, "Root.E5")
  expect_identical(moved$owner, "Root")
  expect_true(moved$ownership_changed)
  expect_identical(network$data$ID[[6L]], "Root.C1.E5")

  conflict_data <- rbind(
    data,
    canonical_test_rows("Root.E5", "edge", "Root.N1", "Root.N3")
  )
  expect_error(
    .tracer_plan_edge_update(
      new_tracer_network(conflict_data), 6L, "Root.C1.N1", "Root.N3"
    ),
    "Choose a different local ID first"
  )

  created <- .tracer_plan_edge_creation(
    network, "Root.C1", "E6", "Root.C1.N1", "Root.N3"
  )
  expect_identical(created$id, "Root.E6")
  expect_true(created$ownership_changed)
})

test_that("subnetwork extraction rebases internal records and reports only boundary edges", {
  data <- canonical_test_rows(
    c(
      "Root.N1", "Root.N2", "Root.C1", "Root.C1.N1", "Root.C1.C2",
      "Root.C1.C2.N1", "Root.C3", "Root.C3.N1",
      "Root.C1.E1", "Root.E2", "Root.E3", "Root.E4", "Root.E5", "Root.E6"
    ),
    c(
      "node", "node", "capsule", "node", "capsule", "node", "capsule", "node",
      rep("edge", 6L)
    ),
    from = c(
      rep("", 8L), "Root.C1.N1", "Root.N1", "Root.C1.N1",
      "Root.C1.C2.N1", "Root.N1", "Root.N1"
    ),
    to = c(
      rep("", 8L), "Root.C1.C2.N1", "Root.C1.N1", "Root.N1",
      "Root.C3.N1", "Root.N2", "Root.C1"
    )
  )
  network <- new_tracer_network(data)
  expect_equal(nrow(validate_tracer_network(network)$errors), 0L)

  plan <- .tracer_network_subnetwork_plan(network, "Root.C1")
  expect_setequal(
    plan$network$data$ID,
    c("Root.N1", "Root.C2", "Root.C2.N1", "Root.E1")
  )
  expect_identical(
    plan$network$data$From[plan$network$data$Type == "edge"],
    "Root.N1"
  )
  expect_identical(
    plan$network$data$To[plan$network$data$Type == "edge"],
    "Root.C2.N1"
  )
  expect_setequal(plan$excluded_edges$id, c("Root.E2", "Root.E3", "Root.E4", "Root.E6"))
  expect_false("Root.E5" %in% plan$excluded_edges$id)
  expect_equal(nrow(validate_tracer_network(plan$network)$errors), 0L)
})

test_that("renaming an element rewrites unique references and permits duplicate repair", {
  network <- canonical_test_network()
  renamed <- rename_tracer_element(network, "Root.N1", "Start")
  expect_identical(renamed$data$ID[1], "Root.Start")
  expect_identical(renamed$data$From[renamed$data$ID == "Root.E1"], "Root.Start")

  duplicated_data <- rbind(network$data, network$data[1, , drop = FALSE])
  duplicated <- new_tracer_network(duplicated_data)
  repaired <- rename_tracer_element(
    duplicated, "Root.N1", "Repaired", row = nrow(duplicated_data)
  )
  expect_identical(repaired$data$ID[nrow(duplicated_data)], "Root.Repaired")
  expect_identical(repaired$data$From[repaired$data$ID == "Root.E1"], "Root.N1")
  expect_error(rename_tracer_element(network, "Root.N1", "N2"), "already exists")
})

test_that("renaming an edge leaves endpoints untouched and repairs duplicates incrementally", {
  data <- canonical_test_rows(
    c("Root.N1", "Root.E1", "Root.E2"), c("node", "edge", "edge"),
    from = c("", "Root.N1", "Root.N1"), to = c("", "Root.N1", "Root.E1")
  )
  renamed <- rename_tracer_element(new_tracer_network(data), "Root.E1", "Other")
  expect_identical(renamed$data$To[3], "Root.E1")

  repeated <- canonical_test_rows(rep("Root.N1", 3), rep("node", 3))
  repeated <- rbind(repeated, canonical_test_rows(rep("Root.N2", 2), rep("node", 2)))
  repaired <- rename_tracer_element(new_tracer_network(repeated), "Root.N1", "A", row = 1)
  expect_identical(repaired$data$ID, c("Root.A", "Root.N1", "Root.N1", "Root.N2", "Root.N2"))
})

test_that("CSV export escapes formula-like cells without touching the source", {
  data <- canonical_test_rows(c("Root.N1", "Root.N2"), c("node", "node"))
  data$Label <- c("=HYPERLINK(\"x\")", "plain")
  safe <- .tracer_table_csv_safe(data)
  expect_identical(safe$Label, c("'=HYPERLINK(\"x\")", "plain"))
  expect_identical(data$Label[1], "=HYPERLINK(\"x\")")
  names(data)[names(data) == "Label"] <- "=cmd"
  expect_true("'=cmd" %in% names(.tracer_table_csv_safe(data)))
})

test_that("deletion plans include affected edges and remove exact canonical rows", {
  network <- canonical_test_network()
  plan <- tracer_network_delete_plan(network, "Root.N1")

  expect_identical(plan$deleted_ids, "Root.N1")
  expect_identical(plan$removed_edges$id, "Root.E1")
  updated <- remove_tracer_element(network, plan$id, row = plan$row)
  expect_false("Root.N1" %in% updated$data$ID)
  expect_false("Root.E1" %in% updated$data$ID)
})

test_that("selected-level replacement rebases IDs and rejects schema mismatches", {
  network <- canonical_test_network()
  imported <- new_tracer_table(canonical_test_rows("Root.New", "node"))
  replacement <- replace_tracer_network_level(network, "Root.c1", imported)

  expect_true("Root.C1.New" %in% replacement$network$data$ID)
  expect_false("Root.C1.N1" %in% replacement$network$data$ID)
  expect_true("Root.N1" %in% replacement$network$data$ID)
  expect_error(
    replace_tracer_network_level(
      network,
      "Root.C1",
      tracer_table_from_json(tracer_table_to_json({
        table <- imported
        names(table$data)[7] <- "Different"
        table
      }))
    ),
    "Optional column names must match"
  )
})

test_that("level replacement rebases unresolved same-level endpoints", {
  network <- canonical_test_network()
  imported <- new_tracer_table(canonical_test_rows(
    c("Root.A", "Root.E"), c("node", "edge"),
    from = c("", "Root.A"), to = c("", "Root.Missing")
  ))
  replacement <- replace_tracer_network_level(network, "Root.C1", imported)
  rebased <- replacement$network$data
  expect_identical(rebased$To[rebased$ID == "Root.C1.E"], "Root.C1.Missing")
})

test_that("importing into an empty capsule preserves all other rows", {
  network <- add_tracer_capsule(canonical_test_network(), "Root", "Empty")
  imported <- new_tracer_table(canonical_test_rows("Root.New", "node"))
  replacement <- replace_tracer_network_level(network, "Root.Empty", imported)

  expect_true("Root.Empty.New" %in% replacement$network$data$ID)
  expect_true(all(network$data$ID %in% replacement$network$data$ID))
})

test_that("validation skips missing edge endpoints and target types", {
  data <- canonical_test_rows(
    c("Root.N1", "Root.N2", "Root.E1", "Root.E2"),
    c("node", "", "edge", "edge"),
    from = c("", "", "Root.N1", "Root.N1"),
    to = c("", "", NA_character_, "Root.N2")
  )
  validation <- validate_tracer_network(new_tracer_network(data))

  expect_s3_class(validation$errors, "data.frame")
})

test_that("network equality ignores row order but preserves schema and values", {
  network <- canonical_test_network()
  reordered <- .tracer_network_from_data(network$data[nrow(network$data):1L, , drop = FALSE])

  expect_true(tracer_network_data_identical(network, reordered))
  reordered$data$Label[1] <- "changed"
  expect_false(tracer_network_data_identical(network, reordered))
})

test_that("edges with two unresolved endpoints can be repaired one endpoint at a time", {
  network <- createExampleTracerNetwork()
  data <- network$data
  row <- which(data$ID == "Root.E6")
  data$From[row] <- "Root.Missing1"
  data$To[row] <- "Root.Missing2"
  broken <- .tracer_network_from_data(data)

  first <- .tracer_plan_edge_update(broken, row, "Root.C1.N1", "Root.Missing2")
  expect_false(first$ownership_changed)
  expect_equal(first$network$data$From[row], "Root.C1.N1")

  second <- .tracer_plan_edge_update(first$network, row, "Root.C1.N1", "Root.C1.N2")
  expect_true(second$ownership_changed)
  expect_equal(second$id, "Root.C1.E6")

  expect_error(
    .tracer_plan_edge_update(network, row, "Root.N1", "Root.Missing"),
    "must identify an existing node"
  )
})

test_that("editing operations preserve unrelated pre-existing errors", {
  example <- createExampleTracerNetwork()
  data <- example$data
  duplicate <- which(data$ID == "Root.N2")
  duplicated <- .tracer_network_from_data(rbind(data, data[duplicate, ], data[duplicate, ]))

  # Deleting one of three duplicates leaves duplicates behind
  reduced <- remove_tracer_element(duplicated, "Root.N2", row = nrow(duplicated$data))
  expect_equal(sum(reduced$data$ID == "Root.N2"), 2L)

  renamed <- rename_tracer_capsule(duplicated, "Root.C1", "Renamed")
  expect_true("Root.Renamed" %in% renamed$data$ID)

  imported <- import_tracer_network_as_capsule(
    duplicated, "Root", "Imported", createExampleTracerNetwork()
  )
  expect_true("Root.Imported" %in% imported$data$ID)
})

test_that("renaming a capsule tolerates unrelated pre-existing ownership errors", {
  network <- createExampleTracerNetwork()
  data <- network$data
  edge <- data[data$ID == "Root.E1", ]
  edge$ID <- "Root.E99"
  edge$From <- "Root.C1"
  edge$To <- "Root.C1.N1"
  broken <- .tracer_network_from_data(rbind(data, edge))

  renamed <- rename_tracer_capsule(broken, "Root.C1.C2", "Checks")
  expect_true("Root.C1.Checks" %in% renamed$data$ID)
})

test_that("renames keep cross-level example edges valid and owned by the same level", {
  network <- createExampleTracerNetwork()
  owners <- function(x) {
    data <- x$data
    stats::setNames(vapply(data$ID[data$Type == "edge"], .tracer_network_owner, character(1)),
                    NULL)
  }

  renamed_node <- rename_tracer_element(network, "Root.C1.N1", "Start")
  expect_identical(owners(renamed_node), owners(network))
  expect_true("Root.C1.Start" %in% renamed_node$data$To)
  expect_equal(nrow(validate_tracer_network(renamed_node)$errors), 0L)

  renamed_edge <- rename_tracer_element(network, "Root.E7", "E7b")
  expect_equal(nrow(validate_tracer_network(renamed_edge)$errors), 0L)
  tables <- .tracer_graph_tables_for_network(renamed_edge, "Root")
  expect_true(any(grepl("Root.E7b", tables$edges$tracer_edge_ids, fixed = TRUE)))
  expect_equal(max(tables$edges$tracer_count), 3L)

  renamed_capsule <- rename_tracer_capsule(network, "Root.C1", "Analysis")
  expect_equal(nrow(validate_tracer_network(renamed_capsule)$errors), 0L)
  expect_false(any(grepl("^Root\\.C1(\\.|$)", renamed_capsule$data$ID)))
  expect_true("Root.Analysis.C2.N1" %in% renamed_capsule$data$To)
  expect_error(rename_tracer_element(network, "Root.E7", "E6"), "already exists")
})

test_that("capsule renames leave unrelated wrongly owned edges untouched", {
  data <- createExampleTracerNetwork()$data
  wrong <- data[data$ID == "Root.E6", ]
  wrong$ID <- "Root.C1.E6"
  network <- .tracer_network_from_data(rbind(data, wrong))

  renamed <- rename_tracer_capsule(network, "Root.C1.C2", "Checks")
  expect_true("Root.C1.E6" %in% renamed$data$ID)
  expect_true("Root.E6" %in% renamed$data$ID)
  expect_true("Root.C1.Checks" %in% renamed$data$ID)
})

test_that("two malformed endpoints can be repaired incrementally without moving early", {
  data <- createExampleTracerNetwork()$data
  row <- which(data$ID == "Root.E6")
  data$From[row] <- "C1.N1"
  data$To[row] <- "Root.C1."
  broken <- .tracer_network_from_data(data)

  first <- .tracer_plan_edge_update(broken, row, "Root.C1.N1", "Root.C1.")
  expect_identical(first$network$data$From[row], "Root.C1.N1")
  expect_identical(first$network$data$To[row], "Root.C1.")
  expect_false(first$ownership_changed)
  expect_identical(first$id, "Root.E6")

  second <- .tracer_plan_edge_update(first$network, row, "Root.C1.N1", "Root.C1.N2")
  expect_true(second$ownership_changed)
  expect_identical(second$id, "Root.C1.E6")
  expect_equal(nrow(validate_tracer_network(second$network)$errors), 0L)
  expect_identical(broken$data, data)
})

test_that("incremental repairs cannot introduce another malformed endpoint", {
  data <- createExampleTracerNetwork()$data
  row <- which(data$ID == "Root.E6")
  data$From[row] <- "Root.Missing"
  broken <- .tracer_network_from_data(data)

  expect_error(
    .tracer_plan_edge_update(broken, row, "Root.C1.N1", "C1.N2"),
    "invalid absolute reference"
  )
  expect_identical(broken$data, data)
})

test_that("capsule renames preserve invalid descendants outside the renamed subtree", {
  data <- createExampleTracerNetwork()$data
  row <- which(data$ID == "Root.C1.N1")
  data$Type[row] <- "unsupported"
  broken <- .tracer_network_from_data(data)

  renamed <- rename_tracer_capsule(broken, "Root.C1.C2", "Checks")
  expect_identical(renamed$data[row, ], data[row, ])
  expect_true("Root.C1.Checks.N1" %in% renamed$data$ID)
  expect_equal(
    validate_tracer_network(renamed)$errors$message,
    validate_tracer_network(broken)$errors$message
  )
})

test_that("a blocked capsule rename with invalid descendants is atomic and retryable", {
  data <- createExampleTracerNetwork()$data
  row <- which(data$ID == "Root.C1.N1")
  data$Type[row] <- "unsupported"
  broken <- .tracer_network_from_data(data)

  expect_error(
    rename_tracer_capsule(broken, "Root.C1", "Analysis"),
    "Repair edge .* before this operation"
  )
  expect_identical(broken$data, data)

  repaired <- broken
  repaired$data$Type[row] <- "node"
  renamed <- rename_tracer_capsule(repaired, "Root.C1", "Analysis")
  expect_true("Root.Analysis.N1" %in% renamed$data$ID)
  expect_equal(nrow(validate_tracer_network(renamed)$errors), 0L)
})
