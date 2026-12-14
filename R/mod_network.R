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

#' Network module server
#'
#' @param id Module ID
#' @param current_network Reactive value containing the canonical `tracer_network`
#' @param selected_path Reactive absolute path for the selected hierarchy level
#' @return Reactive DiagrammeR graph derived from the canonical network
#' @export
mod_network_server <- function(
  id,
  current_network,
  selected_path = NULL
) {
  moduleServer(id, function(input, output, session) {
    if (is.null(selected_path)) selected_path <- reactive(.tracer_network_root)

    level_validation <- reactive({
      validation <- validate_tracer_network(current_network())
      path <- selected_path()
      filter_level <- function(issues) {
        issues[is.na(issues$path) |
          .tracer_id_key(issues$path) == .tracer_id_key(path), , drop = FALSE]
      }
      list(errors = filter_level(validation$errors), warnings = filter_level(validation$warnings))
    })

    graph <- reactive({
      validation <- level_validation()
      if (nrow(validation$errors) > 0L || nrow(validation$warnings) > 0L) {
        return(NULL)
      }

      label_format <- input$label_format
      if (is.null(label_format)) label_format <- .tracer_graph_default_label_format
      graph_tables <- .tracer_graph_tables_for_network(current_network(), selected_path(), label_format)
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