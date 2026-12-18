#' Displays the node or edge that was clicked
#'
#' Node clicks come from the DiagrammeR widget (`input$flowchart_click`). Edge
#' clicks are reported by [initialize_edge_clicks()] as
#' `input$flowchart_edge_click`. Aggregated edges list every underlying edge ID.
#'
#' @param input server input object
#' @param output server output object
#' @param outputId outputId of element for which the clicked ID is shown
#' @param graph Optional reactive DiagrammeR graph used to map graph IDs to
#'   original TraceR IDs
#'
#' @export
displayNodeId <- function(input, output, outputId, graph = NULL) {
  last_click <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$flowchart_click, {
    last_click(list(type = "node", value = input$flowchart_click))
  })
  shiny::observeEvent(input$flowchart_edge_click, {
    last_click(list(type = "edge", value = input$flowchart_edge_click))
  })

  output[[outputId]] <- renderText({
    click <- req(last_click())
    current_graph <- if (is.null(graph)) NULL else shiny::isolate(graph())
    if (identical(click$type, "edge")) {
      .tracer_edge_click_message(current_graph, click$value$title)
    } else {
      .tracer_node_click_message(current_graph, click$value$id[[1]])
    }
  })
}

.tracer_node_click_message <- function(graph, clicked_id) {
  element <- .tracer_graph_node_element(graph, clicked_id)
  if (!is.null(element)) {
    clicked_id <- element$id
    qualifier <- if (isTRUE(element$external)) " (external reference)" else ""
  } else {
    qualifier <- ""
  }
  paste0("You clicked the node", qualifier, ", which has the ID ", clicked_id, ".")
}

# Resolves a DiagrammeR graph node ID (the SVG node title) to its canonical
# TraceR ID and type, or NULL if the graph has no such node.
.tracer_graph_node_element <- function(graph, graph_id) {
  if (is.null(graph) || is.null(graph_id) || length(graph_id) != 1L ||
      is.na(graph_id)) {
    return(NULL)
  }
  nodes <- graph$nodes_df
  if (!all(c("tracer_id", "tracer_type") %in% names(nodes))) return(NULL)
  index <- match(as.character(graph_id), as.character(nodes$id))
  if (is.na(index)) return(NULL)
  list(
    graph_id = nodes$id[[index]],
    id = nodes$tracer_id[[index]],
    type = nodes$tracer_type[[index]],
    external = "tracer_external" %in% names(nodes) &&
      isTRUE(nodes$tracer_external[[index]])
  )
}

# Returns `capsule_id` if it is an existing capsule directly owned by `path` in
# `network`, otherwise NULL. Used before graph-based navigation.
.tracer_graph_navigation_target <- function(network, path, capsule_id, external = FALSE) {
  if (!inherits(network, "tracer_network") ||
      isTRUE(external) ||
      !is.character(capsule_id) || length(capsule_id) != 1L || is.na(capsule_id) ||
      !capsule_id %in% tracer_network_paths(network) ||
      identical(capsule_id, .tracer_network_root) ||
      !identical(.tracer_network_owner(capsule_id), path)) {
    return(NULL)
  }
  capsule_id
}

# `title` is the Graphviz edge title, for example "1->2".
.tracer_edge_click_message <- function(graph, title) {
  fallback <- "You clicked an edge."
  if (is.null(graph) || is.null(title) || length(title) != 1L) return(fallback)
  ends <- regmatches(title, regexec("^(.+?)(?:->|--)(.+)$", title))[[1L]]
  edges <- DiagrammeR::get_edge_df(graph)
  if (length(ends) != 3L || !"tracer_edge_ids" %in% names(edges)) return(fallback)
  index <- which(
    as.character(edges$from) == ends[[2L]] & as.character(edges$to) == ends[[3L]]
  )
  if (length(index) == 0L) return(fallback)
  index <- index[[1L]]
  ids <- strsplit(edges$tracer_edge_ids[[index]], "\n", fixed = TRUE)[[1L]]
  external <- "tracer_external" %in% names(edges) &&
    isTRUE(edges$tracer_external[[index]])
  qualifier <- if (external) " (external connection)" else ""
  if (length(ids) > 1L) {
    paste0(
      "You clicked an aggregated edge representing ", length(ids),
      " edges", qualifier, ": ", paste(ids, collapse = ", "), "."
    )
  } else {
    paste0("You clicked the edge", qualifier, ", which has the ID ", ids, ".")
  }
}
