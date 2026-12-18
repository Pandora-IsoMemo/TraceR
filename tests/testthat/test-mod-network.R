test_that("Network module derives its graph from the shared canonical network", {
  shared_network <- shiny::reactiveVal(new_tracer_network(createExampleTracerTable()))

  shiny::testServer(
    mod_network_server,
    args = list(current_network = shared_network),
    {
      expect_equal(nrow(graph()$nodes_df), 6L)
      expect_equal(nrow(graph()$edges_df), 5L)
      expect_equal(DiagrammeR::get_node_df(graph())$tracer_id[1], "Root.N1")
      expect_equal(DiagrammeR::get_node_df(graph())$label[1], "N1: Research question")
      expect_true(any(graph()$global_attrs$attr == "rankdir" & graph()$global_attrs$value == "TB"))
      expect_true(any(graph()$global_attrs$attr == "layout" & graph()$global_attrs$value == "dot"))
      expect_match(output$flowchart_container$html, "html-widget-output", fixed = TRUE)

      session$setInputs(flowchart_click = list(id = 1))
      expect_match(output$clickMessage, "Root.N1", fixed = TRUE)

      changed_data <- shared_network()$data
      changed_data$Label[1] <- "Revised question"
      changed_data$To[changed_data$ID == "Root.E1"] <- "Root.N3"
      shared_network(new_tracer_network(changed_data))
      session$flushReact()
      expect_equal(DiagrammeR::get_node_df(graph())$label[1], "N1: Revised question")
      expect_equal(DiagrammeR::get_edge_df(graph())$to[1], 3L)

      session$setInputs(label_format = "LocalID")
      session$flushReact()
      expect_equal(DiagrammeR::get_node_df(graph())$label[1], "N1")

      invalid_data <- shared_network()$data
      invalid_data$Type[1] <- "workflow"
      shared_network(new_tracer_network(invalid_data))
      session$flushReact()
      expect_null(graph())
      expect_match(output$flowchart_container$html, "Graph unavailable", fixed = TRUE)
      expect_false(grepl("html-widget-output", output$flowchart_container$html, fixed = TRUE))
    }
  )
})

test_that("Network UI uses its module namespace", {
  ui <- htmltools::tagList(
    mod_sidebar_ui("sidebar"),
    mod_network_ui("network")
  )
  html <- htmltools::renderTags(ui)$html

  expect_match(html, 'id="sidebar-generate_example"', fixed = TRUE)
  expect_false(grepl("sidebar-download_inputs", html, fixed = TRUE))
  expect_false(grepl("Download JSON", html, fixed = TRUE))
  expect_false(grepl("Download Signed JSON", html, fixed = TRUE))
  expect_match(html, 'id="network-label_format"', fixed = TRUE)
  expect_match(html, 'id="network-show_node_labels"', fixed = TRUE)
  expect_match(html, 'id="network-show_edge_counts"', fixed = TRUE)
  expect_match(html, 'id="network-reset_visualization"', fixed = TRUE)
  expect_match(html, "Path.LocalID: Label", fixed = TRUE)
  expect_match(
    html,
    'id="network-toggle_visualization_settings"[^>]*aria-controls="network-visualization_settings"'
  )
  expect_match(html, '<aside id="network-visualization_settings"', fixed = TRUE)
  expect_match(html, 'id="network-node_fillcolor" type="color"[^>]*value="#e3f0fb"')

  settings_start <- regexpr('<aside id="network-visualization_settings"', html, fixed = TRUE)
  expect_lt(regexpr('id="network-label_format"', html, fixed = TRUE), settings_start)
})

test_that("network visualization settings do not change the canonical network or hierarchy", {
  network <- createExampleTracerNetwork()
  original_data <- network$data
  shared_network <- shiny::reactiveVal(network)
  selected_path <- shiny::reactiveVal("Root")

  shiny::testServer(
    mod_network_server,
    args = list(current_network = shared_network, selected_path = selected_path),
    {
      original_ids <- DiagrammeR::get_node_df(graph())$tracer_id

      session$setInputs(
        show_node_labels = FALSE,
        show_capsule_labels = TRUE,
        show_edge_labels = FALSE,
        show_edge_counts = FALSE,
        node_fontsize = 18,
        capsule_fontsize = 12,
        edge_fontsize = 10,
        node_fillcolor = "#112233",
        node_bordercolor = "#445566",
        capsule_fillcolor = "#778899",
        capsule_bordercolor = "#AABBCC",
        node_size = 1.2,
        capsule_width = 2,
        capsule_height = 1
      )
      session$flushReact()

      nodes <- DiagrammeR::get_node_df(graph())
      edges <- DiagrammeR::get_edge_df(graph())
      expect_true(all(nodes$label[nodes$tracer_type == "node"] == " "))
      expect_equal(
        nodes$fontsize[nodes$tracer_type == "node"],
        rep(18, sum(nodes$tracer_type == "node"))
      )
      expect_true(all(edges$label == " "))
      expect_true(all(is.na(edges$headlabel)))
      expect_true(all(!is.na(edges$tracer_edge_ids)))
      expect_identical(nodes$tracer_id, original_ids)
      expect_identical(shared_network()$data, original_data)
      expect_identical(selected_path(), "Root")

      selected_path("Root.C1")
      session$flushReact()
      child_nodes <- DiagrammeR::get_node_df(graph())
      expect_true(all(child_nodes$label[child_nodes$tracer_type == "node"] == " "))
      expect_identical(shared_network()$data, original_data)

      session$setInputs(node_size = 2.1)
      session$flushReact()
      expect_null(graph())
      expect_match(output$visualization_status$html, "node_size", fixed = TRUE)
      expect_identical(shared_network()$data, original_data)
    }
  )
})
