test_that("the sidebar exposes network-wide controls and capsule actions", {
  ui <- htmltools::renderTags(mod_sidebar_ui("sidebar"))$html

  expect_match(ui, "Network Tree ZIP", fixed = TRUE)
  expect_match(ui, "Save", fixed = TRUE)
  expect_match(ui, "Reset", fixed = TRUE)
  expect_match(ui, "Import ZIP as new capsule", fixed = TRUE)
  expect_match(ui, "Session", fixed = TRUE)
})

test_that("graph navigation uses the shared selected path and keeps the sidebar in sync", {
  app_server <- function(input, output, session) {
    state <- mod_working_network_server("working_network")
    sidebar <- mod_sidebar_server(
      "sidebar",
      root_inputs = input,
      unsaved_changes = state$unsaved_changes,
      current_network = state$working_network,
      selected_path = state$selected_path
    )
    mod_network_server(
      "network",
      current_network = state$working_network,
      selected_path = state$selected_path,
      navigate_to = state$navigate_to
    )
    observeEvent(sidebar$capsule_selection(), {
      path <- sidebar$capsule_selection()
      if (!is.null(path)) state$navigate_to(path)
    }, ignoreInit = TRUE)
  }
  render_token <- function(html) {
    regmatches(html, regexpr('(?<=data-tracer-render=")[^"]+', html, perl = TRUE))
  }
  open_capsule <- function(session, output, title) {
    session$setInputs(`network-flowchart_node_event` = list(
      action = "dblclick", title = title,
      render = render_token(output$`network-flowchart_container`$html)
    ))
  }
  sent_tree <- NULL
  testthat::local_mocked_bindings(
    updateTree = function(session, treeId, data) sent_tree <<- data,
    .package = "shinyTree"
  )
  # Returns the selected tree node and the opened nodes on its path.
  tree_state <- function(nodes = sent_tree) {
    for (name in names(nodes)) {
      node <- nodes[[name]]
      if (isTRUE(attr(node, "stselected"))) return(list(selected = name, opened = character()))
      child <- tree_state(node)
      if (!is.null(child)) {
        if (isTRUE(attr(node, "stopened"))) child$opened <- c(name, child$opened)
        return(child)
      }
    }
    NULL
  }

  shiny::testServer(app_server, {
    network <- createExampleTracerNetwork()
    state$install(network, "Root")
    state$save()
    session$flushReact()
    expect_identical(tree_state()$selected, "Root")

    open_capsule(session, output, "4")
    expect_identical(state$selected_path(), "Root.C1")
    expect_identical(tree_state(), list(selected = "C1", opened = "Root"))
    expect_match(output$`sidebar-selected_path`, "Root / C1", fixed = TRUE)
    expect_false(state$unsaved_changes())

    # Sidebar-style navigation back to Root, then graph navigation again.
    state$navigate_to("Root")
    session$flushReact()
    expect_identical(tree_state()$selected, "Root")

    # With unsaved edits, graph navigation uses the shared confirmation flow.
    edited <- network
    edited$data$Label[edited$data$ID == "Root.N1"] <- "Edited"
    state$working_network(edited)
    session$flushReact()
    open_capsule(session, output, "4")
    expect_identical(state$selected_path(), "Root")
    session$setInputs(`working_network-keep_navigation` = 1)
    expect_identical(state$selected_path(), "Root.C1")
    expect_true(state$unsaved_changes())
    expect_identical(state$working_network()$data, edited$data)
    expect_identical(state$saved_network()$data, network$data)

    nested <- state$working_network()
    graph_ids <- regmatches(
      output$`network-flowchart_container`$html,
      regexpr('(?<=data-tracer-capsules=")[^"]+', output$`network-flowchart_container`$html, perl = TRUE)
    )
    nested_id <- jsonlite::fromJSON(gsub("&quot;", '"', graph_ids, fixed = TRUE))
    open_capsule(session, output, nested_id)
    session$setInputs(`working_network-keep_navigation` = 2)
    expect_identical(state$selected_path(), "Root.C1.C2")
    expect_identical(tree_state(), list(selected = "C2", opened = c("Root", "C1")))
    expect_identical(state$working_network()$data, nested$data)
  })
})
