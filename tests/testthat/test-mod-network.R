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
  expect_match(html, "Path.LocalID: Label", fixed = TRUE)
})
