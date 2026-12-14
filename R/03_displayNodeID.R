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
  if (!is.null(graph)) {
    nodes <- DiagrammeR::get_node_df(graph)
    node_index <- match(as.character(clicked_id), as.character(nodes$id))
    if (!is.na(node_index) && "tracer_id" %in% names(nodes)) {
      clicked_id <- nodes$tracer_id[[node_index]]
    }
  }
  paste0("You clicked the node, which has the ID ", clicked_id, ".")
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
  if (length(ids) > 1L) {
    paste0(
      "You clicked an aggregated edge representing ", length(ids),
      " edges: ", paste(ids, collapse = ", "), "."
    )
  } else {
    paste0("You clicked the edge, which has the ID ", ids, ".")
  }
}
