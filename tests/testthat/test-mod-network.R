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

      session$setInputs(flowchart_node_event = list(
        action = "click", title = "1", render = rendered_graph()$render
      ))
      expect_match(output$clickMessage$html, "Root.N1", fixed = TRUE)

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
  dependencies <- htmltools::findDependencies(ui)
  network_dependency <- Filter(
    function(dependency) identical(dependency$name, "tracer-network"),
    dependencies
  )

  expect_length(network_dependency, 1L)
  resolved_dependency <- htmltools::resolveDependencies(network_dependency)[[1]]
  expect_true(file.exists(file.path(resolved_dependency$src$file, "network.js")))
  expect_true(file.exists(file.path(resolved_dependency$src$file, "network.css")))
  expect_match(html, 'id="sidebar-generate_example"', fixed = TRUE)
  expect_false(grepl("sidebar-download_inputs", html, fixed = TRUE))
  expect_false(grepl("Download JSON", html, fixed = TRUE))
  expect_false(grepl("Download Signed JSON", html, fixed = TRUE))
  expect_match(html, 'id="network-label_format"', fixed = TRUE)
  expect_match(
    html,
    '<div class="tracer-graph-selection-bar" role="status" aria-live="polite" aria-atomic="true">',
    fixed = TRUE
  )
  expect_true(
    regexpr('id="network-clickMessage"', html, fixed = TRUE) <
      regexpr('id="network-flowchart_container"', html, fixed = TRUE)
  )
  expect_match(html, 'id="network-show_node_labels"', fixed = TRUE)
  expect_match(html, 'id="network-show_edge_counts"', fixed = TRUE)
  expect_match(html, 'id="network-show_external_connections"', fixed = TRUE)
  expect_match(html, "Show external connections", fixed = TRUE)
  expect_match(html, "External connection", fixed = TRUE)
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

node_event <- function(action, title, render) {
  list(action = action, title = as.character(title), render = render)
}

graph_node_id <- function(graph, tracer_id) {
  nodes <- DiagrammeR::get_node_df(graph)
  nodes$id[nodes$tracer_id == tracer_id]
}

test_that("graph interactions request navigation only into current child capsules", {
  network <- createExampleTracerNetwork()
  original_data <- network$data
  shared_network <- shiny::reactiveVal(network)
  selected_path <- shiny::reactiveVal("Root")
  requests <- character()
  navigate_to <- function(path) {
    requests <<- c(requests, path)
    selected_path(path)
  }

  shiny::testServer(
    mod_network_server,
    args = list(
      current_network = shared_network,
      selected_path = selected_path,
      navigate_to = navigate_to
    ),
    {
      expect_match(output$clickMessage$html, "Double-click a capsule to open it", fixed = TRUE)
      expect_match(output$flowchart_container$html, 'data-tracer-capsules="[&quot;4&quot;]"', fixed = TRUE)

      root_render <- rendered_graph()$render
      capsule <- graph_node_id(graph(), "Root.C1")
      node <- graph_node_id(graph(), "Root.N1")

      session$setInputs(flowchart_node_event = node_event("dblclick", node, root_render))
      session$setInputs(flowchart_node_event = node_event("dblclick", "999", root_render))
      session$setInputs(flowchart_edge_click = list(title = "1->2", render = root_render))
      expect_length(requests, 0L)
      expect_match(output$clickMessage$html, "the edge, which has the ID Root.E1", fixed = TRUE)
      expect_false(grepl("Open", output$clickMessage$html, fixed = TRUE))

      session$setInputs(flowchart_node_event = node_event("click", node, root_render))
      expect_match(output$clickMessage$html, "the node, which has the ID Root.N1", fixed = TRUE)
      expect_false(grepl("Open", output$clickMessage$html, fixed = TRUE))

      session$setInputs(flowchart_node_event = node_event("click", capsule, root_render))
      expect_match(output$clickMessage$html, "the capsule, which has the ID Root.C1", fixed = TRUE)
      expect_match(output$clickMessage$html, "Open Root.C1", fixed = TRUE)
      expect_length(requests, 0L)

      session$setInputs(flowchart_node_event = node_event("dblclick", capsule, root_render))
      expect_identical(requests, "Root.C1")
      expect_identical(selected_path(), "Root.C1")
      expect_false(grepl("Open Root.C1", output$clickMessage$html, fixed = TRUE))

      # Delayed events and stale Open requests from the root graph are ignored,
      # even though graph ID 4 exists again at the new level.
      session$setInputs(flowchart_node_event = node_event("dblclick", capsule, root_render))
      session$setInputs(open_capsule_event = list(id = "Root.C1", render = root_render))
      session$setInputs(flowchart_edge_click = list(title = "1->2", render = root_render))
      expect_identical(requests, "Root.C1")
      expect_match(output$clickMessage$html, "Root.C1", fixed = TRUE)

      child_render <- rendered_graph()$render
      nested <- graph_node_id(graph(), "Root.C1.C2")
      session$setInputs(flowchart_node_event = node_event("click", nested, child_render))
      expect_match(output$clickMessage$html, "Open Root.C1.C2", fixed = TRUE)
      expect_match(output$clickMessage$html, "action-button", fixed = TRUE)
      expect_match(output$clickMessage$html, sprintf('data-tracer-open-render="%s"', child_render), fixed = TRUE)

      # Open is bound to the capsule and render on the button, not to the
      # latest selection: selecting another element first does not change it.
      session$setInputs(flowchart_node_event = node_event("click", graph_node_id(graph(), "Root.C1.N1"), child_render))
      session$setInputs(open_capsule_event = list(id = "Root.C1.N1", render = child_render))
      session$setInputs(open_capsule_event = list(id = "Root.C1.C2", render = "stale"))
      expect_identical(requests, "Root.C1")
      session$setInputs(open_capsule_event = list(id = "Root.C1.C2", render = child_render))
      expect_identical(requests, c("Root.C1", "Root.C1.C2"))
      expect_identical(selected_path(), "Root.C1.C2")

      # Sidebar-style navigation back to Root invalidates the nested graph.
      nested_render <- rendered_graph()$render
      selected_path("Root")
      session$flushReact()
      session$setInputs(flowchart_node_event = node_event("dblclick", "1", nested_render))
      expect_identical(requests, c("Root.C1", "Root.C1.C2"))

      expect_identical(shared_network()$data, original_data)
    }
  )
})

test_that("graph navigation is independent of appearance and works for empty capsules", {
  network <- new_tracer_network(app_rows(
    c("Root.N1", "Root.Empty"), c("node", "capsule")
  ))
  shared_network <- shiny::reactiveVal(network)
  selected_path <- shiny::reactiveVal("Root")
  requests <- character()

  shiny::testServer(
    mod_network_server,
    args = list(
      current_network = shared_network,
      selected_path = selected_path,
      navigate_to = function(path) {
        requests <<- c(requests, path)
        selected_path(path)
      }
    ),
    {
      appearance <- utils::modifyList(.tracer_graph_visualization_defaults(), list(
        show_capsule_labels = FALSE,
        capsule_fillcolor = "#E3F0FB",
        capsule_bordercolor = "#386FA4"
      ))
      do.call(session$setInputs, c(appearance, list(label_format = "LocalID")))
      nodes <- DiagrammeR::get_node_df(graph())
      capsule <- nodes$id[nodes$tracer_type == "capsule"]
      expect_identical(nodes$label[nodes$id == capsule], " ")

      session$setInputs(flowchart_node_event = node_event("dblclick", capsule, rendered_graph()$render))
      expect_identical(requests, "Root.Empty")
      expect_equal(nrow(graph()$nodes_df), 0L)
      expect_match(output$flowchart_container$html, "html-widget-output", fixed = TRUE)
      expect_false(input$show_capsule_labels)
      expect_identical(input$label_format, "LocalID")

      # Unavailable graphs cannot be used for navigation.
      selected_path("Root")
      session$flushReact()
      render <- rendered_graph()$render
      session$setInputs(capsule_width = 99)
      expect_null(graph())
      session$setInputs(flowchart_node_event = node_event("dblclick", capsule, render))
      expect_identical(requests, "Root.Empty")
    }
  )
})

test_that("graph capsule navigation is disabled without a navigation action", {
  shiny::testServer(
    mod_network_server,
    args = list(current_network = shiny::reactiveVal(createExampleTracerNetwork())),
    {
      expect_match(output$flowchart_container$html, 'data-tracer-capsules="[]"', fixed = TRUE)
      expect_null(output$clickMessage$html)
      capsule <- graph_node_id(graph(), "Root.C1")
      session$setInputs(flowchart_node_event = node_event("click", capsule, rendered_graph()$render))
      expect_match(output$clickMessage$html, "Root.C1", fixed = TRUE)
      expect_false(grepl("Open", output$clickMessage$html, fixed = TRUE))
      session$setInputs(flowchart_node_event = node_event("dblclick", capsule, rendered_graph()$render))
      expect_true(inherits(graph(), "dgr_graph"))
    }
  )
})

test_that("external connection toggles re-render safely and external capsules cannot navigate", {
  network <- external_connections_network()
  original_data <- network$data
  shared_network <- shiny::reactiveVal(network)
  selected_path <- shiny::reactiveVal("Root.C1")
  requests <- character()

  shiny::testServer(
    mod_network_server,
    args = list(
      current_network = shared_network,
      selected_path = selected_path,
      navigate_to = function(path) {
        requests <<- c(requests, path)
        selected_path(path)
      }
    ),
    {
      expect_false(isTRUE(input$show_external_connections))
      expect_false(any(DiagrammeR::get_node_df(graph())$tracer_external))
      local_render <- rendered_graph()$render

      session$setInputs(show_external_connections = TRUE)
      session$flushReact()
      external_graph <- graph()
      extended_render <- rendered_graph()$render
      expect_false(identical(local_render, extended_render))
      nodes <- DiagrammeR::get_node_df(external_graph)
      external_capsule <- graph_node_id(external_graph, "Root.C3")
      internal_capsule <- graph_node_id(external_graph, "Root.C1.C2")
      expect_true(nodes$tracer_external[nodes$id == external_capsule])
      expect_false(nodes$tracer_external[nodes$id == internal_capsule])

      selected_path("Root.C1.C2")
      session$flushReact()
      expect_true(isTRUE(input$show_external_connections))
      expect_true("Root.N0" %in% DiagrammeR::get_node_df(graph())$tracer_id)
      selected_path("Root.C1")
      session$flushReact()
      expect_true(isTRUE(input$show_external_connections))
      extended_render <- rendered_graph()$render

      canvas_html <- output$flowchart_container$html
      capsules_json <- regmatches(
        canvas_html,
        regexpr('(?<=data-tracer-capsules=")[^"]+', canvas_html, perl = TRUE)
      )
      capsules <- jsonlite::fromJSON(gsub("&quot;", '"', capsules_json, fixed = TRUE))
      expect_identical(capsules, as.character(internal_capsule))
      expect_false(external_capsule %in% capsules)

      session$setInputs(flowchart_node_event = node_event("click", external_capsule, extended_render))
      expect_match(output$clickMessage$html, "capsule (external reference)", fixed = TRUE)
      expect_match(output$clickMessage$html, "ID Root.C3", fixed = TRUE)
      expect_false(grepl("Open", output$clickMessage$html, fixed = TRUE))
      session$setInputs(flowchart_node_event = node_event("dblclick", external_capsule, extended_render))
      session$setInputs(open_capsule_event = list(id = "Root.C3", render = extended_render))
      expect_length(requests, 0L)

      external_edge <- DiagrammeR::get_edge_df(external_graph)
      aggregate <- which(external_edge$tracer_edge_ids == "Root.E4\nRoot.E5")
      session$setInputs(flowchart_edge_click = list(
        title = paste(external_edge$from[[aggregate]], external_edge$to[[aggregate]], sep = "->"),
        render = extended_render
      ))
      expect_match(output$clickMessage$html, "Root.E4, Root.E5", fixed = TRUE)
      expect_match(output$clickMessage$html, "external connection", fixed = TRUE)

      # A prior render event cannot resolve against the graph after a visibility change.
      session$setInputs(flowchart_node_event = node_event("click", "1", local_render))
      expect_match(output$clickMessage$html, "Root.E4, Root.E5", fixed = TRUE)
      session$setInputs(show_external_connections = FALSE)
      session$flushReact()
      expect_false(any(DiagrammeR::get_node_df(graph())$tracer_external))
      expect_false(any(DiagrammeR::get_node_df(graph())$tracer_id == "Root.N0"))
      expect_identical(shared_network()$data, original_data)
      expect_identical(selected_path(), "Root.C1")
      expect_length(requests, 0L)
    }
  )
})

test_that("relevant invalid external edges are omitted with visible feedback", {
  network <- external_connections_network()
  network$data$From[network$data$ID == "Root.E1"] <- "Root.Missing"
  shared_network <- shiny::reactiveVal(network)

  shiny::testServer(
    mod_network_server,
    args = list(
      current_network = shared_network,
      selected_path = shiny::reactive("Root.C1")
    ),
    {
      session$setInputs(show_external_connections = TRUE)
      session$flushReact()
      expect_false(is.null(graph()))
      expect_match(output$external_status$html, "Root.E1", fixed = TRUE)
      expect_false("Root.E1" %in% DiagrammeR::get_edge_df(graph())$tracer_id)
      expect_true("Root.C1.N1" %in% DiagrammeR::get_node_df(graph())$tracer_id)
    }
  )
})
