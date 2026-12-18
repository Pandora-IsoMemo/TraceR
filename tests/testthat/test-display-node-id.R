test_that("edge click messages list the underlying edge IDs", {
  tables <- .tracer_graph_tables_for_network(createExampleTracerNetwork(), "Root")
  graph <- DiagrammeR::create_graph(directed = TRUE) |>
    DiagrammeR::add_node_df(tables$nodes) |>
    DiagrammeR::add_edge_df(tables$edges)

  aggregated <- which(tables$edges$tracer_count > 1L)[[1L]]
  title <- paste0(tables$edges$from[[aggregated]], "->", tables$edges$to[[aggregated]])
  expect_match(.tracer_edge_click_message(graph, title), "aggregated edge representing 3 edges: Root.E3, Root.E6, Root.E7")

  single <- paste0(tables$edges$from[[1L]], "->", tables$edges$to[[1L]])
  expect_match(.tracer_edge_click_message(graph, single), "the edge, which has the ID Root.E1")
  expect_match(.tracer_edge_click_message(graph, "99->100"), "You clicked an edge")
})

test_that("graph nodes resolve to canonical IDs and types", {
  tables <- .tracer_graph_tables_for_network(createExampleTracerNetwork(), "Root")
  tables <- .tracer_apply_graph_visualization(
    tables, list(show_node_labels = FALSE, show_capsule_labels = FALSE)
  )
  graph <- DiagrammeR::create_graph(directed = TRUE) |>
    DiagrammeR::add_node_df(tables$nodes)
  capsule <- tables$nodes$id[tables$nodes$tracer_id == "Root.C1"]

  element <- .tracer_graph_node_element(graph, as.character(capsule))
  expect_identical(element[c("id", "type")], list(id = "Root.C1", type = "capsule"))
  expect_identical(.tracer_graph_node_element(graph, 1L)$type, "node")
  expect_null(.tracer_graph_node_element(graph, "999"))
  expect_null(.tracer_graph_node_element(graph, NULL))
  expect_null(.tracer_graph_node_element(NULL, "1"))
  expect_match(.tracer_node_click_message(graph, "1"), "Root.N1", fixed = TRUE)
})

test_that("navigation targets must be existing direct child capsules", {
  network <- createExampleTracerNetwork()
  expect_identical(.tracer_graph_navigation_target(network, "Root", "Root.C1"), "Root.C1")
  expect_identical(.tracer_graph_navigation_target(network, "Root.C1", "Root.C1.C2"), "Root.C1.C2")
  expect_null(.tracer_graph_navigation_target(network, "Root", "Root.C1.C2"))
  expect_null(.tracer_graph_navigation_target(network, "Root.C1", "Root.C1"))
  expect_null(.tracer_graph_navigation_target(network, "Root", "Root.N1"))
  expect_null(.tracer_graph_navigation_target(network, "Root", "Root.Missing"))
  expect_null(.tracer_graph_navigation_target(network, "Root", "Root"))
  expect_null(.tracer_graph_navigation_target(network, "Root", NA_character_))
})
