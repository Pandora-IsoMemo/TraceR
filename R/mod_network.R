#' Network module UI
#'
#' @param id Module ID
#' @return Network graph UI
#' @export
mod_network_ui <- function(id) {
  ns <- NS(id)
  defaults <- .tracer_graph_visualization_defaults()
  settings_id <- ns("visualization_settings")

  font_input <- function(name, label) {
    numericInput(ns(name), label, value = defaults[[name]], min = 6, max = 24, step = 1)
  }
  half <- function(...) column(6, ...)

  tagList(
    .tracer_network_dependency(),
    tags$div(
      id = ns("graph_layout"),
      class = "tracer-graph-layout",
      tags$div(
        class = "tracer-graph-toolbar",
        tags$div(
          class = "tracer-graph-toolbar-left",
          selectInput(
            ns("label_format"),
            "Display labels as",
            choices = .tracer_graph_label_formats,
            selected = .tracer_graph_default_label_format
          )
        ),
        checkboxInput(
          ns("show_external_connections"),
          "Show external connections",
          value = defaults$show_external_connections
        ),
        tags$button(
          id = ns("toggle_visualization_settings"),
          type = "button",
          class = "btn btn-default tracer-graph-settings-toggle",
          `aria-controls` = settings_id,
          `aria-expanded` = "false",
          icon("gear"),
          " Graph settings"
        )
      ),
      tags$div(
        class = "tracer-graph-body",
        tags$div(
          class = "tracer-graph-main",
          uiOutput(ns("graph_status")),
          uiOutput(ns("visualization_status")),
          uiOutput(ns("external_status")),
          tags$div(
            class = "tracer-graph-legend",
            role = "note",
            `aria-label` = "Network graph legend",
            tags$span(class = "tracer-legend-item",
              tags$span(class = "tracer-legend-node"),
              "Internal node"
            ),
            tags$span(class = "tracer-legend-item",
              tags$span(class = "tracer-legend-capsule"),
              "Internal capsule"
            ),
            tags$span(class = "tracer-legend-item",
              tags$span(class = "tracer-legend-node tracer-legend-external"),
              "External node"
            ),
            tags$span(class = "tracer-legend-item",
              tags$span(class = "tracer-legend-capsule tracer-legend-external"),
              "External capsule"
            ),
            tags$span(class = "tracer-legend-item",
              tags$span(class = "tracer-legend-edge"),
              "Locally owned edge"
            ),
            tags$span(class = "tracer-legend-item",
              tags$span(class = "tracer-legend-edge tracer-legend-external"),
              "External connection"
            )
          ),
          tags$div(
            class = "tracer-graph-selection-bar",
            role = "status",
            `aria-live` = "polite",
            `aria-atomic` = "true",
            uiOutput(ns("clickMessage"))
          ),
          uiOutput(ns("flowchart_container"))
        ),
        tags$aside(
          id = settings_id,
          class = "tracer-graph-settings",
          `aria-label` = "Graph settings",
          tags$h4("Labels"),
          fluidRow(
            half(checkboxInput(ns("show_node_labels"), "Node labels", defaults$show_node_labels)),
            half(checkboxInput(ns("show_capsule_labels"), "Capsule labels", defaults$show_capsule_labels))
          ),
          fluidRow(
            half(checkboxInput(ns("show_edge_labels"), "Edge labels", defaults$show_edge_labels)),
            half(checkboxInput(ns("show_edge_counts"), "Edge counts", defaults$show_edge_counts))
          ),
          tags$h5("Font size (pt)"),
          fluidRow(
            half(font_input("node_fontsize", "Nodes")),
            half(font_input("capsule_fontsize", "Capsules"))
          ),
          fluidRow(half(font_input("edge_fontsize", "Edges and counts"))),
          tags$h4("Nodes"),
          fluidRow(
            half(.tracer_color_input(ns("node_fillcolor"), "Fill", defaults$node_fillcolor)),
            half(.tracer_color_input(ns("node_bordercolor"), "Border", defaults$node_bordercolor))
          ),
          fluidRow(half(numericInput(
            ns("node_size"), "Diameter (in)",
            value = defaults$node_size, min = 0.3, max = 2, step = 0.1
          ))),
          tags$h4("Capsules"),
          fluidRow(
            half(.tracer_color_input(ns("capsule_fillcolor"), "Fill", defaults$capsule_fillcolor)),
            half(.tracer_color_input(ns("capsule_bordercolor"), "Border", defaults$capsule_bordercolor))
          ),
          fluidRow(
            half(numericInput(
              ns("capsule_width"), "Min. width (in)",
              value = defaults$capsule_width, min = 0.5, max = 4, step = 0.1
            )),
            half(numericInput(
              ns("capsule_height"), "Min. height (in)",
              value = defaults$capsule_height, min = 0.3, max = 2, step = 0.1
            ))
          ),
          actionButton(ns("reset_visualization"), "Reset to defaults", icon = icon("rotate-left"))
        )
      )
    ),
    tags$hr()
  )
}

.tracer_color_input <- function(inputId, label, value) {
  tags$div(
    class = "form-group shiny-input-container tracer-color-input-container",
    tags$label(class = "control-label", `for` = inputId, label),
    tags$input(
      id = inputId,
      type = "color",
      class = "form-control tracer-color-input",
      value = tolower(value)
    )
  )
}

.tracer_update_color_input <- function(session, inputId, value) {
  session$sendInputMessage(inputId, list(value = tolower(value)))
}

.tracer_network_dependency <- function() {
  htmltools::htmlDependency(
    name = "tracer-network",
    version = as.character(utils::packageVersion("TraceR")),
    src = c(file = "network"),
    package = "TraceR",
    script = "network.js",
    stylesheet = "network.css"
  )
}

#' Network module server
#'
#' Single-clicking a graph element shows its canonical ID or IDs. When
#' `navigate_to` is supplied, double-clicking a capsule, or using the
#' **Open** button shown after single-clicking it, requests navigation into
#' that capsule. Requests are only made for capsules of the currently rendered
#' graph that still exist directly below `selected_path`; stale or invalid
#' interactions are ignored. The **Show external connections** visualization
#' setting adds graph-only references across the selected subnetwork boundary;
#' it does not change canonical network data or edge ownership.
#'
#' @param id Module ID
#' @param current_network Reactive value containing the canonical `tracer_network`
#' @param selected_path Reactive absolute path for the selected hierarchy level
#' @param navigate_to Optional function called with a capsule's absolute path
#'   to request navigation, normally the application-level navigation action
#'   (for example `mod_working_network_server()`'s `navigate_to()`). When
#'   `NULL`, graph-based capsule navigation is disabled.
#' @return Reactive DiagrammeR graph derived from the canonical network.
#'   Visualization controls affect only the derived graph, not network data.
#' @export
mod_network_server <- function(
  id,
  current_network,
  selected_path = NULL,
  navigate_to = NULL
) {
  moduleServer(id, function(input, output, session) {
    if (is.null(selected_path)) selected_path <- reactive(.tracer_network_root)

    visualization_settings <- reactive({
      settings <- list(
        show_node_labels = input$show_node_labels,
        show_capsule_labels = input$show_capsule_labels,
        show_edge_labels = input$show_edge_labels,
        show_edge_counts = input$show_edge_counts,
        show_external_connections = input$show_external_connections,
        node_fontsize = input$node_fontsize,
        capsule_fontsize = input$capsule_fontsize,
        edge_fontsize = input$edge_fontsize,
        node_fillcolor = input$node_fillcolor,
        node_bordercolor = input$node_bordercolor,
        capsule_fillcolor = input$capsule_fillcolor,
        capsule_bordercolor = input$capsule_bordercolor,
        node_size = input$node_size,
        capsule_width = input$capsule_width,
        capsule_height = input$capsule_height
      )
      if (all(vapply(settings, is.null, logical(1)))) {
        .tracer_graph_visualization_defaults()
      } else {
        .tracer_graph_visualization_settings(settings)
      }
    })
    visualization_error <- reactive({
      .tracer_graph_visualization_error(visualization_settings())
    })

    level_validation <- reactive({
      validation <- validate_tracer_network(current_network())
      path <- selected_path()
      filter_level <- function(issues) {
        issues[is.na(issues$path) |
          .tracer_id_key(issues$path) == .tracer_id_key(path), , drop = FALSE]
      }
      list(errors = filter_level(validation$errors), warnings = filter_level(validation$warnings))
    })

    graph_tables <- reactive({
      validation <- level_validation()
      if (nrow(validation$errors) > 0L || nrow(validation$warnings) > 0L) {
        return(NULL)
      }
      if (!is.null(visualization_error())) return(NULL)
      label_format <- input$label_format
      if (is.null(label_format)) label_format <- .tracer_graph_default_label_format
      tables <- .tracer_graph_tables_for_network(
        current_network(), selected_path(), label_format,
        show_external_connections = visualization_settings()$show_external_connections
      )
      .tracer_apply_graph_visualization(tables, visualization_settings())
    })

    graph <- reactive({
      tables <- graph_tables()
      if (is.null(tables)) return(NULL)
      result <- DiagrammeR::create_graph(directed = TRUE) |>
        DiagrammeR::add_global_graph_attrs(attr = "layout", value = "dot", attr_type = "graph") |>
        DiagrammeR::add_global_graph_attrs(attr = "rankdir", value = "TB", attr_type = "graph") |>
        DiagrammeR::add_node_df(tables$nodes)
      if (nrow(tables$edges) > 0L) {
        result <- DiagrammeR::add_edge_df(result, tables$edges)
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

    output$visualization_status <- renderUI({
      error <- visualization_error()
      if (is.null(error)) return(NULL)

      tags$div(
        class = "alert alert-danger",
        role = "alert",
        tags$strong("Graph not rendered because visualization settings are invalid"),
        tags$p(error)
      )
    })

    output$external_status <- renderUI({
      tables <- graph_tables()
      if (is.null(tables)) return(NULL)
      issues <- attr(tables, "external_issues")
      if (length(issues) == 0L) return(NULL)
      tags$div(
        class = "alert alert-warning",
        role = "alert",
        tags$strong("Some relevant connections were omitted:"),
        tags$ul(lapply(unique(issues), tags$li))
      )
    })

    # Each graph computation gets a new render token. Browser events carry the
    # token of the graph they came from, so delayed events from an older render
    # (other level, edited network, changed appearance) are ignored.
    render_count <- 0L
    rendered_graph <- reactive({
      current <- graph()
      if (is.null(current)) return(NULL)
      render_count <<- render_count + 1L
      list(graph = current, render = as.character(render_count))
    })
    current_render <- function(render) {
      rendered <- rendered_graph()
      if (is.null(rendered) || is.null(render) ||
          !identical(as.character(render), rendered$render)) {
        return(NULL)
      }
      rendered
    }

    output$flowchart_container <- renderUI({
      rendered <- rendered_graph()
      if (is.null(rendered)) {
        message <- if (!is.null(visualization_error())) {
          "Graph unavailable until the visualization settings are valid."
        } else {
          "Graph unavailable until the table has no validation errors or warnings."
        }
        return(tags$div(
          class = "network-placeholder",
          message
        ))
      }

      nodes <- rendered$graph$nodes_df
      capsules <- if (is.null(navigate_to)) {
        character()
      } else {
        internal_capsule <- nodes$tracer_type == "capsule" &
          ("tracer_external" %in% names(nodes) & !nodes$tracer_external)
        as.character(nodes$id[internal_capsule])
      }
      tags$div(
        class = "tracer-graph-canvas",
        `data-tracer-render` = rendered$render,
        `data-tracer-capsules` = as.character(jsonlite::toJSON(capsules)),
        DiagrammeR::grVizOutput(session$ns("flowchart"), width = "800px", height = "800px")
      )
    })

    output$flowchart <- DiagrammeR::renderGrViz({
      withProgress(renderFlowchart(graph),
        message = "Rendering graph...",
        value = 0.75
      )
    })

    observeEvent(input$reset_visualization, {
      defaults <- .tracer_graph_visualization_defaults()
      updateCheckboxInput(session, "show_node_labels", value = defaults$show_node_labels)
      updateCheckboxInput(session, "show_capsule_labels", value = defaults$show_capsule_labels)
      updateCheckboxInput(session, "show_edge_labels", value = defaults$show_edge_labels)
      updateCheckboxInput(session, "show_edge_counts", value = defaults$show_edge_counts)
      updateCheckboxInput(
        session, "show_external_connections",
        value = defaults$show_external_connections
      )
      updateNumericInput(session, "node_fontsize", value = defaults$node_fontsize)
      updateNumericInput(session, "capsule_fontsize", value = defaults$capsule_fontsize)
      updateNumericInput(session, "edge_fontsize", value = defaults$edge_fontsize)
      .tracer_update_color_input(session, "node_fillcolor", defaults$node_fillcolor)
      .tracer_update_color_input(session, "node_bordercolor", defaults$node_bordercolor)
      .tracer_update_color_input(session, "capsule_fillcolor", defaults$capsule_fillcolor)
      .tracer_update_color_input(session, "capsule_bordercolor", defaults$capsule_bordercolor)
      updateNumericInput(session, "node_size", value = defaults$node_size)
      updateNumericInput(session, "capsule_width", value = defaults$capsule_width)
      updateNumericInput(session, "capsule_height", value = defaults$capsule_height)
    }, ignoreInit = TRUE)

    last_click <- reactiveVal(NULL)

    # Validates a resolved capsule against the current network and level
    # before passing it to the application-level navigation.
    request_navigation <- function(element) {
      if (is.null(navigate_to) || !identical(element$type, "capsule") ||
          isTRUE(element$external)) return(invisible(NULL))
      target <- .tracer_graph_navigation_target(
        current_network(), selected_path(), element$id,
        external = element$external
      )
      if (!is.null(target)) navigate_to(target)
      invisible(NULL)
    }

    observeEvent(input$flowchart_node_event, {
      event <- input$flowchart_node_event
      rendered <- current_render(event$render)
      if (is.null(rendered)) return()
      element <- .tracer_graph_node_element(rendered$graph, event$title)
      if (is.null(element)) return()
      if (identical(event$action, "dblclick")) {
        request_navigation(element)
        return()
      }
      last_click(list(
        message = paste0(
          "You clicked the ", element$type,
          if (isTRUE(element$external)) " (external reference)" else "",
          ", which has the ID ", element$id, "."
        ),
        element = element,
        render = rendered$render
      ))
    })

    observeEvent(input$flowchart_edge_click, {
      event <- input$flowchart_edge_click
      rendered <- current_render(event$render)
      if (is.null(rendered)) return()
      last_click(list(message = .tracer_edge_click_message(rendered$graph, event$title)))
    })

    open_target <- reactive({
      click <- last_click()
      element <- click$element
      if (is.null(navigate_to) || is.null(element) || !identical(element$type, "capsule") ||
          isTRUE(element$external) || is.null(current_render(click$render))) {
        return(NULL)
      }
      .tracer_graph_navigation_target(
        current_network(), selected_path(), element$id,
        external = element$external
      )
    })

    # Open events carry the capsule ID and render token shown on the button, so
    # a click on an outdated button cannot open a later selection.
    observeEvent(input$open_capsule_event, {
      event <- input$open_capsule_event
      rendered <- current_render(event$render)
      if (is.null(rendered) || !is.character(event$id) || length(event$id) != 1L) return()
      nodes <- rendered$graph$nodes_df
      index <- which(nodes$tracer_id == event$id & nodes$tracer_type == "capsule")
      if (length(index) != 1L ||
          ("tracer_external" %in% names(nodes) &&
            isTRUE(nodes$tracer_external[[index]]))) return()
      request_navigation(list(id = event$id, type = "capsule", external = FALSE))
    })

    output$clickMessage <- renderUI({
      click <- last_click()
      if (is.null(click)) {
        rendered <- rendered_graph()
        if (is.null(navigate_to) || is.null(rendered) ||
            !any(rendered$graph$nodes_df$tracer_type == "capsule")) {
          return(NULL)
        }
        return(tags$p(class = "help-block", "Double-click a capsule to open it."))
      }
      target <- open_target()
      tags$p(
        class = "tracer-graph-click-message",
        click$message,
        if (!is.null(target)) {
          htmltools::tagAppendAttributes(
            actionButton(
              session$ns("open_capsule_button"),
              paste("Open", target),
              title = "Open this capsule (or double-click it in the graph)",
              `data-tracer-open` = target,
              `data-tracer-open-render` = click$render
            ),
            class = "btn-xs"
          )
        }
      )
    })

    initialize_edge_clicks(session$ns("flowchart_container"), session$ns("flowchart_edge_click"))
    .tracer_initialize_node_events(session$ns("flowchart_container"), session$ns("flowchart_node_event"))
    .tracer_initialize_open_capsule_events(session$ns("clickMessage"), session$ns("open_capsule_event"))
    initialize_graph_zooming(session$ns("flowchart_container"))

    graph
  })
}