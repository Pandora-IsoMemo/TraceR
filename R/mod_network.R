#' Network module UI
#'
#' @param id Module ID
#' @return Network graph UI
#' @export
mod_network_ui <- function(id) {
  ns <- NS(id)

  tagList(
    tags$br(),
    selectInput(
      ns("label_format"),
      "Display labels as",
      choices = .tracer_graph_label_formats,
      selected = .tracer_graph_default_label_format,
      width = "100%"
    ),
    uiOutput(ns("graph_status")),
    uiOutput(ns("flowchart_container")),
    textOutput(ns("clickMessage")),
    tags$hr()
  )
}

#' Network sidebar UI
#'
#' Deprecated compatibility wrapper for [mod_sidebar_ui()].
#'
#' @param id Module ID
#' @return Shared sidebar controls UI
#' @seealso [mod_sidebar_ui()]
#' @export
mod_network_sidebar_ui <- function(id) {
  deprecate_warn(
    "26.11.1",
    "TraceR::mod_network_sidebar_ui()",
    details = "Use mod_sidebar_ui() instead."
  )
  mod_sidebar_ui(id)
}

#' Network module server
#'
#' @param id Module ID
#' @param private_key Deprecated and unused; use the table module for signed table JSON downloads
#' @param public_key Deprecated and unused; use the table JSON importer for signature verification
#' @param current_table Deprecated compatibility input containing a `tracer_table`;
#'   use `current_network` containing a `tracer_network` instead
#' @param current_network Reactive value containing the canonical `tracer_network`
#' @param selected_path Reactive absolute path for the selected hierarchy level
#' @return Reactive DiagrammeR graph derived from the network or compatibility table
#' @export
mod_network_server <- function(
  id,
  private_key = NULL,
  public_key = NULL,
  current_table = NULL,
  current_network = NULL,
  selected_path = NULL
) {
  if (!is.null(current_table)) {
    deprecate_warn(
      "26.12.2",
      "TraceR::mod_network_server(current_table = )",
      details = "Use current_network with a tracer_network instead."
    )
  }
  if (!is.null(private_key) || !is.null(public_key)) {
    deprecate_warn(
      "26.11.1",
      if (!is.null(private_key)) {
        "TraceR::mod_network_server(private_key = )"
      } else {
        "TraceR::mod_network_server(public_key = )"
      },
      details = "The private_key and public_key arguments are legacy graph-JSON features and are no longer used."
    )
  }

  moduleServer(id, function(input, output, session) {
    if (is.null(current_network) && is.null(current_table)) {
      current_table <- reactive(new_tracer_table())
    }
    if (is.null(selected_path)) selected_path <- reactive(.tracer_network_root)

    level_validation <- reactive({
      if (!is.null(current_network)) {
        validation <- validate_tracer_network(current_network())
        path <- selected_path()
        filter_level <- function(issues) {
          issues[is.na(issues$path) |
            .tracer_id_key(issues$path) == .tracer_id_key(path), , drop = FALSE]
        }
        return(list(errors = filter_level(validation$errors), warnings = filter_level(validation$warnings)))
      }
      validate_tracer_table(current_table())
    })

    graph <- reactive({
      validation <- level_validation()
      if (nrow(validation$errors) > 0L || nrow(validation$warnings) > 0L) {
        return(NULL)
      }

      label_format <- input$label_format
      if (is.null(label_format)) label_format <- .tracer_graph_default_label_format
      graph_tables <- if (!is.null(current_network)) {
        .tracer_graph_tables_for_network(current_network(), selected_path(), label_format)
      } else {
        as.graph_tables(current_table(), label_format = label_format)
      }
      result <- DiagrammeR::create_graph(directed = TRUE) |>
        DiagrammeR::add_global_graph_attrs(attr = "layout", value = "dot", attr_type = "graph") |>
        DiagrammeR::add_global_graph_attrs(attr = "rankdir", value = "TB", attr_type = "graph") |>
        DiagrammeR::add_node_df(graph_tables$nodes)
      if (nrow(graph_tables$edges) > 0L) {
        result <- DiagrammeR::add_edge_df(result, graph_tables$edges)
      }
      result
    })

    output$graph_status <- renderUI({
      validation <- level_validation()
      issues <- c(validation$errors$message, validation$warnings$message)
      if (length(issues) == 0L) return(NULL)

      tags$div(
        class = if (nrow(validation$errors) > 0L) "alert alert-danger" else "alert alert-warning",
        role = "alert",
        tags$strong("Network not rendered because the table is invalid"),
        tags$ul(lapply(issues, tags$li))
      )
    })

    output$flowchart_container <- renderUI({
      if (is.null(graph())) {
        return(tags$div(
          class = "network-placeholder",
          "Graph unavailable until the table has no validation errors or warnings."
        ))
      }

      DiagrammeR::grVizOutput(session$ns("flowchart"), width = "800px", height = "800px")
    })

    output$flowchart <- DiagrammeR::renderGrViz({
      withProgress(renderFlowchart(graph),
        message = "Rendering graph...",
        value = 0.75
      )
    })

    displayNodeId(input, output, outputId = "clickMessage", graph = graph)
    initialize_edge_clicks(session$ns("flowchart_container"), session$ns("flowchart_edge_click"))
    initialize_graph_zooming(session$ns("flowchart_container"))

    graph
  })
}