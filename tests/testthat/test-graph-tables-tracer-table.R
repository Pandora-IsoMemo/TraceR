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

test_that("external graph projection adds only relevant canonical references", {
  network <- external_connections_network()
  expect_equal(nrow(validate_tracer_network(network)$errors), 0L)

  local <- .tracer_graph_tables_for_network(network, "Root.C1")
  extended <- .tracer_graph_tables_for_network(
    network, "Root.C1", show_external_connections = TRUE
  )
  nodes <- extended$nodes
  edges <- extended$edges

  expect_false("Root.C1" %in% nodes$tracer_id)
  expect_true("Root.C1.N1" %in% nodes$tracer_id)
  expect_true("Root.C1.C2" %in% nodes$tracer_id)
  expect_false("Root.C1.C2.N1" %in% nodes$tracer_id)
  expect_false("Root.C4.N1" %in% nodes$tracer_id)
  expect_false("Root.C3.N1" %in% nodes$tracer_id)
  expect_true(all(c("Root.N0", "Root.C2.N1", "Root.C2", "Root.C3", "Root.C10.N1") %in%
    nodes$tracer_id[nodes$tracer_external]))
  expect_equal(sum(nodes$tracer_external), 5L)

  aggregated <- which(edges$tracer_edge_ids == "Root.E4\nRoot.E5")
  expect_length(aggregated, 1L)
  expect_identical(edges$tracer_count[[aggregated]], 2L)
  expect_identical(edges$tracer_external[[aggregated]], TRUE)
  expect_identical(edges$from[[aggregated]], nodes$id[nodes$tracer_id == "Root.N0"])
  expect_identical(edges$to[[aggregated]], nodes$id[nodes$tracer_id == "Root.C1.C2"])

  expect_true(all(c("Root.E1", "Root.E2", "Root.E3", "Root.E6", "Root.E8", "Root.E10") %in%
    unlist(strsplit(edges$tracer_edge_ids, "\n", fixed = TRUE))))
  expect_true("Root.C1.E7" %in% unlist(strsplit(edges$tracer_edge_ids, "\n", fixed = TRUE)))
  expect_false("Root.E9" %in% unlist(strsplit(edges$tracer_edge_ids, "\n", fixed = TRUE)))
  represented_ids <- unlist(strsplit(edges$tracer_edge_ids, "\n", fixed = TRUE))
  expect_false(anyDuplicated(represented_ids) > 0L)
  forward <- which(edges$tracer_edge_ids == "Root.E4\nRoot.E5")
  reverse <- which(edges$tracer_edge_ids == "Root.E8")
  expect_identical(edges$from[[forward]], edges$to[[reverse]])
  expect_identical(edges$to[[forward]], edges$from[[reverse]])
  expect_equal(sum(edges$tracer_count), 9L)
  expect_equal(nrow(edges), 8L)
  expect_equal(sum(edges$tracer_external), 7L)
  expect_setequal(local$edges$tracer_edge_ids, "Root.C1.E7")

  nested <- .tracer_graph_tables_for_network(
    network, "Root.C1.C2", show_external_connections = TRUE
  )
  expect_true(all(c("Root.C1.C2.N1", "Root.C1.C2.N2", "Root.N0", "Root.C1.N1") %in%
    nested$nodes$tracer_id))
  expect_false("Root.C1.C2" %in% nested$nodes$tracer_id)
  expect_true(all(nested$nodes$tracer_external[
    match(c("Root.N0", "Root.C1.N1"), nested$nodes$tracer_id)
  ]))

  root_local <- .tracer_graph_tables_for_network(network, "Root")
  root_extended <- .tracer_graph_tables_for_network(
    network, "Root", show_external_connections = TRUE
  )
  expect_identical(root_extended$nodes$tracer_id, root_local$nodes$tracer_id)
  expect_identical(root_extended$edges$tracer_edge_ids, root_local$edges$tracer_edge_ids)
  expect_false(any(root_extended$nodes$tracer_external))
  expect_false(any(root_extended$edges$tracer_external))
})

test_that("external graph projection resolves IDs case-insensitively and reports invalid relevant edges", {
  network <- external_connections_network()
  network$data$From[network$data$ID == "Root.E1"] <- "Root.n0"
  graph <- .tracer_graph_tables_for_network(
    network, "Root.C1", show_external_connections = TRUE
  )
  expect_true("Root.N0" %in% graph$nodes$tracer_id[graph$nodes$tracer_external])
  expect_true("Root.E1" %in% unlist(strsplit(graph$edges$tracer_edge_ids, "\n", fixed = TRUE)))
  expect_length(attr(graph, "external_issues"), 0L)

  network$data$From[network$data$ID == "Root.E1"] <- "Root.Missing"
  graph <- .tracer_graph_tables_for_network(
    network, "Root.C1", show_external_connections = TRUE
  )
  represented_ids <- unlist(strsplit(graph$edges$tracer_edge_ids, "\n", fixed = TRUE))
  expect_false("Root.E1" %in% represented_ids)
  expect_true(any(grepl("Root.E1", attr(graph, "external_issues"), fixed = TRUE)))
  expect_true("Root.C1.N1" %in% graph$nodes$tracer_id)

  network$data$From[network$data$ID == "Root.E1"] <- "Root.N0"
  network$data$To[network$data$ID == "Root.E9"] <- "Root.Missing"
  graph <- .tracer_graph_tables_for_network(
    network, "Root.C1", show_external_connections = TRUE
  )
  expect_false(any(grepl("Root.E9", attr(graph, "external_issues"), fixed = TRUE)))
  expect_true("Root.C1.N1" %in% graph$nodes$tracer_id)

  ambiguous_network <- external_connections_network()
  ambiguous_data <- rbind(
    ambiguous_network$data,
    ambiguous_network$data[
      ambiguous_network$data$ID == "Root.C10.N1", , drop = FALSE
    ]
  )
  graph <- .tracer_graph_tables_for_network(
    new_tracer_network(ambiguous_data), "Root.C1",
    show_external_connections = TRUE
  )
  expect_false("Root.C10.N1" %in% graph$nodes$tracer_id)
  expect_true(any(grepl("Root.E10", attr(graph, "external_issues"), fixed = TRUE)))

  wrong_owner <- external_connections_network()
  wrong_owner$data$ID[wrong_owner$data$ID == "Root.E1"] <- "Root.C2.E1"
  graph <- .tracer_graph_tables_for_network(
    wrong_owner, "Root.C1", show_external_connections = TRUE
  )
  expect_false("Root.C2.E1" %in% graph$edges$tracer_id)
  expect_true(any(grepl("Root.C2.E1", attr(graph, "external_issues"), fixed = TRUE)))
})

test_that("external graph styling preserves shapes and internal settings", {
  tables <- .tracer_graph_tables_for_network(
    external_connections_network(), "Root.C1",
    show_external_connections = TRUE
  )
  settings <- .tracer_graph_visualization_defaults()
  settings$node_fillcolor <- "#112233"
  settings$node_bordercolor <- "#445566"
  settings$capsule_fillcolor <- "#778899"
  settings$capsule_bordercolor <- "#AABBCC"
  settings$show_node_labels <- FALSE
  settings$show_capsule_labels <- FALSE
  settings$show_edge_labels <- FALSE
  settings$show_edge_counts <- FALSE
  settings$node_fontsize <- 18
  settings$capsule_fontsize <- 12
  settings$edge_fontsize <- 10
  settings$node_size <- 1.2
  settings$capsule_width <- 2
  settings$capsule_height <- 1
  styled <- .tracer_apply_graph_visualization(tables, settings)

  external_nodes <- styled$nodes$tracer_external
  expect_identical(styled$nodes$shape[external_nodes], c("circle", "circle", "box", "box", "circle"))
  expect_true(all(styled$nodes$fillcolor[external_nodes] == "#F2F2F2"))
  expect_true(all(styled$nodes$color[external_nodes] == "#777777"))
  expect_true(all(grepl("dashed", styled$nodes$style[external_nodes], fixed = TRUE)))
  expect_true(all(styled$nodes$label[external_nodes] == " "))
  expect_equal(
    styled$nodes$fontsize[external_nodes],
    ifelse(styled$nodes$tracer_type[external_nodes] == "capsule", 12, 18)
  )
  expect_equal(
    styled$nodes$width[external_nodes],
    ifelse(styled$nodes$tracer_type[external_nodes] == "capsule", 2, 1.2)
  )
  expect_true(all(styled$edges$label == " "))
  expect_true(all(is.na(styled$edges$headlabel)))
  expect_equal(styled$edges$fontsize, rep(10, nrow(styled$edges)))
  internal_nodes <- !external_nodes
  expect_true(all(styled$nodes$fillcolor[internal_nodes & styled$nodes$tracer_type == "node"] == "#112233"))
  expect_true(all(styled$nodes$fillcolor[internal_nodes & styled$nodes$tracer_type == "capsule"] == "#778899"))

  external_edges <- styled$edges$tracer_external
  expect_true(all(styled$edges$style[external_edges] == "dashed"))
  expect_true(all(styled$edges$color[external_edges] == "#777777"))
  expect_true(all(styled$edges$style[!external_edges] == "solid"))
  expect_identical(styled$edges$tracer_edge_ids, tables$edges$tracer_edge_ids)
  svg <- DiagrammeRsvg::export_svg(
    DiagrammeR::render_graph(make_diagrammer_graph(styled), as_svg = TRUE)
  )
  expect_match(svg, "stroke-dasharray", fixed = TRUE)
  expect_false("style" %in% names(.tracer_apply_graph_visualization(
    .tracer_graph_tables_for_network(createExampleTracerNetwork(), "Root"),
    .tracer_graph_visualization_defaults()
  )$edges))
})

test_that("local edges stay black regardless of external connection visibility", {
  network <- external_connections_network()
  settings <- .tracer_graph_visualization_defaults()
  for (path in c("Root", "Root.C1")) {
    for (show_external in c(FALSE, TRUE, FALSE)) {
      settings$show_external_connections <- show_external
      tables <- .tracer_graph_tables_for_network(
        network, path, show_external_connections = show_external
      )
      styled <- .tracer_apply_graph_visualization(tables, settings)
      local_edges <- styled$edges[!styled$edges$tracer_external, , drop = FALSE]
      expect_gt(nrow(local_edges), 0L)
      expect_identical(local_edges$color, rep("black", nrow(local_edges)))
    }
  }
})

test_that("visualization styling changes appearance but preserves graph metadata", {
  tables <- .tracer_graph_tables_for_network(createExampleTracerNetwork(), "Root")
  original <- tables
  defaults <- .tracer_graph_visualization_defaults()
  expect_false(defaults$show_external_connections)
  expect_false(.tracer_graph_visualization_settings(list(node_size = 1))$show_external_connections)
  invalid_external <- defaults
  invalid_external$show_external_connections <- "yes"
  expect_match(.tracer_graph_visualization_error(invalid_external), "show_external_connections")
  styled <- .tracer_apply_graph_visualization(tables, defaults)

  expect_identical(styled$nodes$shape, tables$nodes$shape)
  expect_identical(styled$nodes$label, tables$nodes$label)
  expect_identical(styled$nodes$tracer_id, tables$nodes$tracer_id)
  expect_identical(styled$edges$from, tables$edges$from)
  expect_identical(styled$edges$to, tables$edges$to)
  expect_identical(styled$edges$tracer_id, tables$edges$tracer_id)
  expect_identical(styled$edges$tracer_count, tables$edges$tracer_count)
  expect_identical(styled$edges$tracer_edge_ids, tables$edges$tracer_edge_ids)
  expect_identical(tables, original)
  build_svg <- function(graph_tables) {
    DiagrammeRsvg::export_svg(
      DiagrammeR::render_graph(make_diagrammer_graph(graph_tables), as_svg = TRUE)
    )
  }
  is_capsule <- tables$nodes$tracer_type == "capsule"
  expect_equal(styled$nodes$fontsize, rep(defaults$node_fontsize, nrow(tables$nodes)))
  expect_equal(styled$nodes$width, ifelse(is_capsule, defaults$capsule_width, defaults$node_size))
  expect_equal(styled$nodes$height, ifelse(is_capsule, defaults$capsule_height, defaults$node_size))
  expect_equal(styled$edges$fontsize, rep(defaults$edge_fontsize, nrow(tables$edges)))
  expect_equal(styled$edges$labelfontsize, rep(defaults$edge_fontsize, nrow(tables$edges)))

  default_svg <- build_svg(styled)
  expect_match(default_svg, 'font-size="14.00"', fixed = TRUE)
  expect_false(grepl('font-size="10.00"', default_svg, fixed = TRUE))
  expect_false(grepl('font-size="8.00"', default_svg, fixed = TRUE))

  # Changing one control must not alter the other elements' configured appearance
  one_changed <- defaults
  one_changed$node_fontsize <- 18
  partial <- .tracer_apply_graph_visualization(tables, one_changed)
  expect_equal(partial$nodes$fontsize, ifelse(is_capsule, defaults$capsule_fontsize, 18))
  expect_equal(partial$edges$fontsize, styled$edges$fontsize)
  expect_equal(partial$nodes$width, styled$nodes$width)

  custom <- defaults
  custom$show_node_labels <- FALSE
  custom$show_edge_labels <- FALSE
  custom$show_edge_counts <- FALSE
  custom$node_fontsize <- 18
  custom$capsule_fontsize <- 12
  custom$edge_fontsize <- 10
  custom$node_fillcolor <- "#112233"
  custom$node_bordercolor <- "#445566"
  custom$capsule_fillcolor <- "#778899"
  custom$capsule_bordercolor <- "#AABBCC"
  custom$node_size <- 1.2
  custom$capsule_width <- 2
  custom$capsule_height <- 1
  styled <- .tracer_apply_graph_visualization(tables, custom)

  is_capsule <- tables$nodes$tracer_type == "capsule"
  expect_true(all(styled$nodes$label[!is_capsule] == " "))
  expect_identical(styled$nodes$label[is_capsule], tables$nodes$label[is_capsule])
  expect_equal(styled$nodes$fontsize, ifelse(is_capsule, 12, 18))
  expect_equal(styled$nodes$fillcolor, ifelse(is_capsule, "#778899", "#112233"))
  expect_equal(styled$nodes$color, ifelse(is_capsule, "#AABBCC", "#445566"))
  expect_equal(styled$nodes$width, ifelse(is_capsule, 2, 1.2))
  expect_equal(styled$nodes$height, ifelse(is_capsule, 1, 1.2))
  expect_true(all(styled$edges$label == " "))
  expect_true(all(is.na(styled$edges$headlabel)))
  expect_equal(styled$edges$fontsize, rep(10, nrow(tables$edges)))
  expect_equal(styled$edges$labelfontsize, rep(10, nrow(tables$edges)))
  expect_identical(styled$edges$tracer_count, tables$edges$tracer_count)
  expect_identical(styled$edges$tracer_edge_ids, tables$edges$tracer_edge_ids)
  expect_match(build_svg(styled), "<svg")

  counts_only_hidden <- defaults
  counts_only_hidden$show_edge_counts <- FALSE
  styled <- .tracer_apply_graph_visualization(tables, counts_only_hidden)
  expect_identical(styled$edges$label, tables$edges$label)
  expect_true(all(is.na(styled$edges$headlabel)))

  edge_labels_hidden <- defaults
  edge_labels_hidden$show_edge_labels <- FALSE
  styled <- .tracer_apply_graph_visualization(tables, edge_labels_hidden)
  expect_true(all(styled$edges$label == " "))
  expect_identical(styled$edges$headlabel, tables$edges$headlabel)

  capsule_labels_hidden <- defaults
  capsule_labels_hidden$show_capsule_labels <- FALSE
  styled <- .tracer_apply_graph_visualization(tables, capsule_labels_hidden)
  is_capsule <- tables$nodes$tracer_type == "capsule"
  expect_identical(styled$nodes$label[!is_capsule], tables$nodes$label[!is_capsule])
  expect_true(all(styled$nodes$label[is_capsule] == " "))

  custom$node_fillcolor <- "red"
  expect_match(.tracer_graph_visualization_error(custom), "node_fillcolor")
  expect_error(.tracer_apply_graph_visualization(tables, custom), "node_fillcolor")
  custom$node_fillcolor <- defaults$node_fillcolor
  custom$node_size <- 2.1
  expect_match(.tracer_graph_visualization_error(custom), "node_size")
})