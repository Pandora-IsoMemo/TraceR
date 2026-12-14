make_graph_table <- function(ids, labels, types, from = rep(NA_character_, length(ids)), to = rep(NA_character_, length(ids))) {
  data <- new_tracer_table()$data
  absolute_id <- function(value) {
    if (is.na(value) || !nzchar(value) || startsWith(value, "Root.")) value else paste0("Root.", value)
  }
  if (length(ids) > 0L) {
    data[seq_along(ids), ] <- NA_character_
  }
  data$ID <- vapply(ids, absolute_id, character(1))
  data$Label <- labels
  data$Type <- types
  data$From <- vapply(from, absolute_id, character(1))
  data$To <- vapply(to, absolute_id, character(1))
  new_tracer_table(data)
}

make_diagrammer_graph <- function(graph_tables) {
  graph <- DiagrammeR::create_graph() |>
    DiagrammeR::add_node_df(graph_tables$nodes)
  if (nrow(graph_tables$nodes) > 0L) {
    graph <- DiagrammeR::add_edge_df(graph, graph_tables$edges)
  }
  graph
}

test_that("empty tracer_tables convert to typed empty graph tables and render", {
  graph_tables <- as.graph_tables(new_tracer_table())

  expect_type(graph_tables, "list")
  expect_named(graph_tables, c("nodes", "edges"))
  expect_s3_class(graph_tables$nodes, "data.frame")
  expect_s3_class(graph_tables$edges, "data.frame")
  expect_equal(nrow(graph_tables$nodes), 0L)
  expect_equal(nrow(graph_tables$edges), 0L)
  expect_identical(names(graph_tables$nodes)[1:3], c("id", "type", "label"))
  expect_identical(names(graph_tables$edges)[1:4], c("id", "from", "to", "rel"))
  expect_type(graph_tables$nodes$id, "integer")
  expect_type(graph_tables$edges$from, "integer")

  svg <- DiagrammeRsvg::export_svg(
    DiagrammeR::render_graph(make_diagrammer_graph(graph_tables), as_svg = TRUE)
  )
  expect_match(svg, "<svg")
})

test_that("nodes and capsules map to styled nodes and edges use mapped graph IDs", {
  table <- make_graph_table(
    ids = c("edge-loop", "capsule-x", "edge-link", "node-A", "edge-parallel", "node-B"),
    labels = c(NA_character_, NA_character_, "Contains", "Same label", "Same label", "Same label"),
    types = c("edge", "capsule", "edge", "node", "edge", "node"),
    from = c("node-A", NA_character_, "node-A", NA_character_, "node-A", NA_character_),
    to = c("node-A", NA_character_, "capsule-x", NA_character_, "node-B", NA_character_)
  )
  table$data[["Unique identifier"]] <- c("edge-uid", "capsule-uid", "edge-uid-2", "node-uid", "edge-uid-3", "node-uid-2")
  original <- table

  graph_tables <- as.graph_tables(table)

  expect_equal(graph_tables$nodes$id, c(1L, 2L, 3L))
  expect_equal(graph_tables$nodes$tracer_id, c("Root.capsule-x", "Root.node-A", "Root.node-B"))
  expect_equal(graph_tables$nodes$type, c("capsule", "node", "node"))
  expect_equal(graph_tables$nodes$tracer_type, graph_tables$nodes$type)
  expect_equal(graph_tables$nodes$tracer_unique_identifier, c("capsule-uid", "node-uid", "node-uid-2"))
  expect_equal(
    graph_tables$nodes$label,
    c("capsule-x", "node-A: Same label", "node-B: Same label")
  )
  expect_equal(graph_tables$nodes$shape, c("box", "circle", "circle"))
  expect_equal(graph_tables$nodes$style, c("rounded,filled", "filled", "filled"))
  expect_equal(graph_tables$nodes$fillcolor[1], "#D9F0ED")
  expect_equal(graph_tables$nodes$fillcolor[2], "#E3F0FB")
  expect_equal(graph_tables$nodes$color[1], "#176B66")
  expect_equal(graph_tables$nodes$color[2], "#386FA4")

  expect_equal(graph_tables$edges$id, 1:3)
  expect_equal(graph_tables$edges$from, c(2L, 2L, 2L))
  expect_equal(graph_tables$edges$to, c(2L, 1L, 3L))
  expect_equal(graph_tables$edges$tracer_id, c("Root.edge-loop", "Root.edge-link", "Root.edge-parallel"))
  expect_equal(graph_tables$edges$tracer_type, rep("edge", 3))
  expect_equal(graph_tables$edges$tracer_unique_identifier, c("edge-uid", "edge-uid-2", "edge-uid-3"))
  expect_equal(
    graph_tables$edges$label,
    c("edge-loop", "edge-link: Contains", "edge-parallel: Same label")
  )
  expect_identical(table, original)
})

test_that("empty node and edge labels fall back to their IDs", {
  table <- make_graph_table(
    ids = c("node", "edge"),
    labels = c("", NA_character_),
    types = c("node", "edge"),
    from = c(NA_character_, "node"),
    to = c(NA_character_, "node")
  )

  graph_tables <- as.graph_tables(table)

  expect_identical(graph_tables$nodes$label, "node")
  expect_identical(graph_tables$edges$label, "edge")
})

test_that("graph label formats display IDs and labels as selected", {
  table <- make_graph_table(
    ids = c("node", "capsule", "edge", "edge-labeled"),
    labels = c("Shared", "", NA_character_, "Related"),
    types = c("node", "capsule", "edge", "edge"),
    from = c(NA_character_, NA_character_, "node", "node"),
    to = c(NA_character_, NA_character_, "capsule", "capsule")
  )
  expected <- list(
    "LocalID: Label" = list(
      nodes = c("node: Shared", "capsule"),
      edges = c("edge", "edge-labeled: Related")
    ),
    "Label" = list(
      nodes = c("Shared", "Root.capsule"),
      edges = c("Root.edge", "Related")
    ),
    "LocalID" = list(
      nodes = c("node", "capsule"),
      edges = c("edge", "edge-labeled")
    ),
    "Path.LocalID: Label" = list(
      nodes = c("Root.node: Shared", "Root.capsule"),
      edges = c("Root.edge", "Root.edge-labeled: Related")
    ),
    "Path.LocalID" = list(
      nodes = c("Root.node", "Root.capsule"),
      edges = c("Root.edge", "Root.edge-labeled")
    )
  )

  for (format in names(expected)) {
    graph_tables <- as.graph_tables(table, label_format = format)
    expect_identical(graph_tables$nodes$label, expected[[format]]$nodes)
    expect_identical(graph_tables$edges$label, expected[[format]]$edges)
  }

  expect_error(as.graph_tables(table, label_format = "Unknown"), "label_format")
})

test_that("conversion ignores blank editing rows and supports reordered and renamed optional columns", {
  data <- make_graph_table("source-id", "Source", "node")$data
  blank <- data
  blank[1, ] <- NA_character_
  data <- rbind(data, blank)
  names(data)[7:11] <- c("Author", "Year", "Description", "Source", "Notes")
  data <- data[c("Notes", "Type", "ID", "Label", "From", "To", "Unique identifier", "Author", "Year", "Description", "Source")]

  converted <- as.graph_tables(new_tracer_table(data))

  expect_equal(nrow(converted$nodes), 1L)
  expect_equal(nrow(converted$edges), 0L)
  expect_equal(converted$nodes$tracer_id, "Root.source-id")
})

test_that("validation errors and unresolved references prevent conversion", {
  duplicate_ids <- make_graph_table(
    ids = c("duplicate", "duplicate"),
    labels = c("A", "B"),
    types = c("node", "capsule")
  )
  expect_error(as.graph_tables(duplicate_ids), "validation errors")

  unknown_reference <- make_graph_table(
    ids = c("edge", "node"),
    labels = c("", "Node"),
    types = c("edge", "node"),
    from = c("missing", NA_character_),
    to = c("node", NA_character_)
  )
  expect_error(as.graph_tables(unknown_reference), "unresolved edge references")

  edge_reference <- make_graph_table(
    ids = c("edge-1", "edge-2", "node"),
    labels = c("one", "two", "Node"),
    types = c("edge", "edge", "node"),
    from = c("node", "node", NA_character_),
    to = c("node", "edge-1", NA_character_)
  )
  expect_error(as.graph_tables(edge_reference), "validation errors")
})

test_that("graph endpoint lookups use case-folded and NFC-normalized IDs", {
  decomposed_e_acute <- paste0("Root.e", intToUtf8(769))
  table <- make_graph_table(
    ids = c("N1", "é", "E1", "E2"),
    labels = c("First", "Second", "links", "returns"),
    types = c("node", "node", "edge", "edge"),
    from = c(NA_character_, NA_character_, "Root.n1", decomposed_e_acute),
    to = c(NA_character_, NA_character_, "Root.é", "Root.N1")
  )

  validation <- validate_tracer_table(table)
  graph_tables <- as.graph_tables(table)

  expect_equal(nrow(validation$errors), 0L)
  expect_equal(nrow(validation$warnings), 0L)
  expect_identical(graph_tables$edges$from, c(1L, 2L))
  expect_identical(graph_tables$edges$to, c(2L, 1L))
})

test_that("converted tables build and render in DiagrammeR", {
  table <- make_graph_table(
    ids = c("capsule", "node-a", "node-b", "edge-a", "edge-b"),
    labels = c("Container", "A", NA_character_, "Connects", NA_character_),
    types = c("capsule", "node", "node", "edge", "edge"),
    from = c(NA_character_, NA_character_, NA_character_, "node-a", "node-b"),
    to = c(NA_character_, NA_character_, NA_character_, "node-b", "capsule")
  )

  graph_tables <- as.graph_tables(table)
  graph <- make_diagrammer_graph(graph_tables)
  svg <- DiagrammeRsvg::export_svg(DiagrammeR::render_graph(graph, as_svg = TRUE))

  expect_match(svg, "<svg")
  expect_equal(nrow(DiagrammeR::get_node_df(graph)), 3L)
  expect_equal(nrow(DiagrammeR::get_edge_df(graph)), 2L)
  expect_true(all(c("tracer_id", "tracer_type") %in% names(DiagrammeR::get_node_df(graph))))
  expect_true(all(c("tracer_id", "tracer_type") %in% names(DiagrammeR::get_edge_df(graph))))
  expect_equal(sum(graph_tables$nodes$shape == "circle"), 2L)
  expect_equal(sum(graph_tables$nodes$shape == "box"), 1L)
})

test_that("network graph projection aggregates directed edges without changing actual endpoints", {
  data <- new_tracer_table()$data
  data <- data[rep(1L, 15L), , drop = FALSE]
  data[] <- ""
  data$ID <- c(
    "Root.N1", "Root.C1", "Root.C1.N1", "Root.C1.C2", "Root.C1.C2.N1",
    "Root.C2", "Root.C2.N1",
    "Root.E1", "Root.E2", "Root.E3", "Root.E6", "Root.E7",
    "Root.C1.E4", "Root.C1.E5", "Root.C1.E8"
  )
  data$Type <- c(
    "node", "capsule", "node", "capsule", "node",
    "capsule", "node",
    rep("edge", 8L)
  )
  data$From <- c(
    rep("", 7L),
    "Root.N1", "Root.N1", "Root.C1.N1", "Root.C1", "Root.C2",
    "Root.C1.N1", "Root.C1.C2.N1", "Root.C1.N1"
  )
  data$To <- c(
    rep("", 7L),
    "Root.C1.N1", "Root.C1.N1", "Root.C2.N1", "Root.C2", "Root.C1",
    "Root.C1.C2.N1", "Root.C1.N1", "Root.C1.C2.N1"
  )
  data$Label[8:15] <- c("first", "different", "same", "same", "reverse", "inside", "back", "inside")
  network <- new_tracer_network(data)
  expect_equal(nrow(validate_tracer_network(network)$errors), 0L)

  root_graph <- .tracer_graph_tables_for_network(network, "Root")
  aggregate <- which(root_graph$edges$tracer_count == 2L)
  expect_length(aggregate, 2L)
  expect_true(all(root_graph$edges$headlabel[aggregate] == "#2"))
  different_labels <- aggregate[grepl("Root.E1", root_graph$edges$tracer_edge_ids[aggregate], fixed = TRUE)]
  same_label <- aggregate[grepl("Root.E3", root_graph$edges$tracer_edge_ids[aggregate], fixed = TRUE)]
  expect_identical(root_graph$edges$label[[different_labels]], " ")
  expect_identical(root_graph$edges$label[[same_label]], "E3: same")
  expect_setequal(
    strsplit(root_graph$edges$tracer_edge_ids[[same_label]], "\n", fixed = TRUE)[[1L]],
    c("Root.E3", "Root.E6")
  )
  expect_equal(sum(root_graph$edges$tracer_count), 5L)

  child_graph <- .tracer_graph_tables_for_network(network, "Root.C1")
  expect_equal(nrow(child_graph$edges), 2L)
  expect_true(all(child_graph$edges$tracer_id %in% c("Root.C1.E4", "Root.C1.E5", "Root.C1.E8")))
  expect_identical(
    get_tracer_table(network, "Root.C1")$data$From[
      get_tracer_table(network, "Root.C1")$data$Type == "edge"
    ],
    c("Root.C1.N1", "Root.C1.C2.N1", "Root.C1.N1")
  )

  graph <- make_diagrammer_graph(root_graph)
  svg <- DiagrammeRsvg::export_svg(DiagrammeR::render_graph(graph, as_svg = TRUE))
  expect_match(svg, "#2")
  expect_match(svg, "#b45309")
  expect_true("Root.C1.E4" %in% network$data$ID)
})