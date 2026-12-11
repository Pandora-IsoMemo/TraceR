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
