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

# Calls a function of the `tracer-network` JavaScript dependency. The
# dependency is added to the page here as well, so the helpers also work in
# apps that do not use `mod_network_ui()`; the call waits until the script is
# available. Arguments must already be JSON-encoded.
.tracer_run_network_js <- function(fn, ...) {
  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(session)) {
    shiny::insertUI("head", "beforeEnd", .tracer_network_dependency(),
      immediate = TRUE, session = session
    )
  }
  call <- paste0(fn, "(", paste(c(...), collapse = ", "), ");")
  shinyjs::runjs(paste0(
    "(function run() {",
    " if (typeof ", fn, " === 'function') { ", call, " } else { setTimeout(run, 50); }",
    " })();"
  ))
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
  .tracer_run_network_js("traceRInitializeEdgeClicks", output_id, input_id)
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
  .tracer_run_network_js("traceRInitializeNodeEvents", container_id, input_id)
}

.tracer_initialize_open_capsule_events <- function(outputId, inputId) {
  output_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  input_id <- jsonlite::toJSON(inputId, auto_unbox = TRUE)
  .tracer_run_network_js("traceRInitializeOpenCapsuleEvents", output_id, input_id)
}

#' Initialize panzoom
#'
#' @param outputId Graph output ID, including any Shiny module namespace
#' @export
initialize_graph_zooming <- function(outputId = "flowchart") {
  output_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  .tracer_run_network_js("traceRInitializeGraphZooming", output_id)
}
