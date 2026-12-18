#' Render flowchart
#'
#' @param graph reactive graph object
#' @return rendered flowchart
#' @export
renderFlowchart <- function(graph) {
  req(graph())
  tryCatch(
    {
      render_graph(graph(), as_svg = TRUE)
    },
    error = function(e) {
      message <- paste("An error occurred while creating the graph:", e$message, sep = "\n")
      shinyalert(
        title = "Error",
        text = message,
        type = "error"
      )
      return(NULL)
    }
  )
}

#' Report edge clicks to Shiny
#'
#' DiagrammeR only reports node clicks, so edge clicks are forwarded from the
#' rendered SVG as `inputId`, holding the Graphviz edge title (for example
#' `1->2`). Inside the Network module, the payload also contains the `render`
#' token of the graph that was clicked.
#'
#' @param outputId Graph container ID, including any Shiny module namespace
#' @param inputId Namespaced Shiny input ID that receives the click
#' @export
initialize_edge_clicks <- function(outputId, inputId) {
  output_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  input_id <- jsonlite::toJSON(inputId, auto_unbox = TRUE)
  shinyjs::runjs(paste0(
    "traceRInitializeEdgeClicks(", output_id, ", ", input_id, ");"
  ))
}

# Forwards node clicks and double-clicks inside `outputId` to `inputId` as
# `{action, title, render}`. Listeners use the capture phase because panzoom
# stops double-click propagation on the graph container. Pointer movements
# beyond a small threshold (panning) are not reported. Capsule nodes listed in
# the container's `data-tracer-capsules` get the `tracer-graph-capsule` class,
# clicks highlight the selected graph element, and double-clicks on capsules
# are not passed on to panzoom.
.tracer_initialize_node_events <- function(outputId, inputId) {
  container_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  input_id <- jsonlite::toJSON(inputId, auto_unbox = TRUE)
  shinyjs::runjs(paste0(
    "traceRInitializeNodeEvents(", container_id, ", ", input_id, ");"
  ))
}

.tracer_initialize_open_capsule_events <- function(outputId, inputId) {
  output_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  input_id <- jsonlite::toJSON(inputId, auto_unbox = TRUE)
  shinyjs::runjs(paste0(
    "traceRInitializeOpenCapsuleEvents(", output_id, ", ", input_id, ");"
  ))
}

#' Initialize panzoom
#'
#' @param outputId Graph output ID, including any Shiny module namespace
#' @export
initialize_graph_zooming <- function(outputId = "flowchart") {
  output_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  shinyjs::runjs(paste0("traceRInitializeGraphZooming(", output_id, ");"))
}
