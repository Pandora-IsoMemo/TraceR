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
    .tracer_graph_settings_dependencies(),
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
        tags$button(
          id = ns("toggle_visualization_settings"),
          type = "button",
          class = "btn btn-default tracer-graph-settings-toggle",
          `aria-controls` = settings_id,
          `aria-expanded` = "false",
          onclick = "traceRToggleGraphSettings(this);",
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

.tracer_graph_settings_dependencies <- function() {
  singleton(tags$head(
    tags$style(htmltools::HTML("
      .tracer-graph-toolbar {
        display: flex; align-items: flex-end; justify-content: space-between;
        gap: 1em; margin: 1em 0 0.5em;
      }
      .tracer-graph-toolbar .form-group { margin-bottom: 0; }
      .tracer-graph-toolbar-left { flex: 0 1 320px; min-width: 200px; }
      .tracer-graph-toolbar-left .shiny-input-container { width: 100%; }
      .tracer-graph-body { display: flex; align-items: flex-start; gap: 1em; }
      .tracer-graph-main { flex: 1 1 auto; min-width: 0; }
      .tracer-graph-canvas { overflow-x: auto; }
      .tracer-graph-selection-bar {
        position: sticky; top: 80px; z-index: 5; min-height: 3.25em;
        display: flex; align-items: center; padding: 0.5em 0.75em;
        margin-bottom: 0.5em; border-bottom: 1px solid #ddd;
        background: #fff;
      }
      .tracer-graph-selection-bar p { margin: 0; }
      .tracer-graph-settings {
        display: none; flex: 0 0 300px; padding: 0.75em 1em;
        border: 1px solid #ddd; border-radius: 4px; background: #f8f9fa;
        position: sticky; top: 80px; max-height: calc(100vh - 100px); overflow-y: auto;
      }
      .tracer-graph-layout.settings-open .tracer-graph-settings { display: block; }
      .tracer-graph-settings h4 { margin-top: 0.5em; }
      .tracer-graph-settings h5 { margin: 0.25em 0; font-weight: bold; }
      .tracer-graph-settings .shiny-input-container { width: 100%; }
      .tracer-graph-settings .checkbox { margin-top: 0; }
      .tracer-graph-settings .row { margin-left: -5px; margin-right: -5px; }
      .tracer-graph-settings .row > [class*='col-'] { padding-left: 5px; padding-right: 5px; }
      .tracer-color-input { padding: 2px 4px; height: 34px; cursor: pointer; }
      .tracer-graph-capsule { cursor: pointer; }
      .tracer-graph-selected path,
      .tracer-graph-selected polygon,
      .tracer-graph-selected ellipse,
      .tracer-graph-selected rect {
        stroke: #f0ad4e !important; stroke-width: 3px !important;
      }
      .tracer-graph-click-message .btn { margin-left: 0.5em; }
    ")),
    tags$script(htmltools::HTML("
      function traceRToggleGraphSettings(button) {
        var layout = button.closest('.tracer-graph-layout');
        if (!layout) return;
        var open = layout.classList.toggle('settings-open');
        button.setAttribute('aria-expanded', open ? 'true' : 'false');
        button.classList.toggle('active', open);
      }
      (function() {
        var binding = new Shiny.InputBinding();
        $.extend(binding, {
          find: function(scope) { return $(scope).find('input.tracer-color-input'); },
          getValue: function(el) { return el.value; },
          setValue: function(el, value) { el.value = value; },
          subscribe: function(el, callback) {
            $(el).on('input.traceRColor change.traceRColor', function() { callback(true); });
          },
          unsubscribe: function(el) { $(el).off('.traceRColor'); },
          getRatePolicy: function() { return { policy: 'debounce', delay: 250 }; },
          receiveMessage: function(el, data) {
            if (data.hasOwnProperty('value') && typeof data.value === 'string') {
              this.setValue(el, data.value.toLowerCase());
              $(el).trigger('change');
            }
          }
        });
        Shiny.inputBindings.register(binding, 'traceR.colorInput');
      })();
    "))
  ))
}

#' Network module server
#'
#' Single-clicking a graph element shows its canonical ID or IDs. When
#' `navigate_to` is supplied, double-clicking a capsule, or using the
#' **Open** button shown after single-clicking it, requests navigation into
#' that capsule. Requests are only made for capsules of the currently rendered
#' graph that still exist directly below `selected_path`; stale or invalid
#' interactions are ignored.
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

    graph <- reactive({
      validation <- level_validation()
      if (nrow(validation$errors) > 0L || nrow(validation$warnings) > 0L) {
        return(NULL)
      }
      if (!is.null(visualization_error())) return(NULL)

      label_format <- input$label_format
      if (is.null(label_format)) label_format <- .tracer_graph_default_label_format
      graph_tables <- .tracer_graph_tables_for_network(current_network(), selected_path(), label_format)
      graph_tables <- .tracer_apply_graph_visualization(graph_tables, visualization_settings())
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
        as.character(nodes$id[nodes$tracer_type == "capsule"])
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
      if (is.null(navigate_to) || !identical(element$type, "capsule")) return(invisible(NULL))
      target <- .tracer_graph_navigation_target(current_network(), selected_path(), element$id)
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
        message = paste0("You clicked the ", element$type, ", which has the ID ", element$id, "."),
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
          is.null(current_render(click$render))) {
        return(NULL)
      }
      .tracer_graph_navigation_target(current_network(), selected_path(), element$id)
    })

    # Open events carry the capsule ID and render token shown on the button, so
    # a click on an outdated button cannot open a later selection.
    observeEvent(input$open_capsule, {
      event <- input$open_capsule
      rendered <- current_render(event$render)
      if (is.null(rendered) || !is.character(event$id) || length(event$id) != 1L) return()
      nodes <- rendered$graph$nodes_df
      if (!any(nodes$tracer_id == event$id & nodes$tracer_type == "capsule")) return()
      request_navigation(list(id = event$id, type = "capsule"))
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
          tags$button(
            type = "button",
            class = "btn btn-default btn-xs",
            title = "Open this capsule (or double-click it in the graph)",
            `data-tracer-open` = target,
            `data-tracer-open-render` = click$render,
            onclick = sprintf(
              "Shiny.setInputValue(%s, {id: this.dataset.tracerOpen, render: this.dataset.tracerOpenRender}, {priority: 'event'});",
              jsonlite::toJSON(session$ns("open_capsule"), auto_unbox = TRUE)
            ),
            paste("Open", target)
          )
        }
      )
    })

    initialize_edge_clicks(session$ns("flowchart_container"), session$ns("flowchart_edge_click"))
    .tracer_initialize_node_events(session$ns("flowchart_container"), session$ns("flowchart_node_event"))
    initialize_graph_zooming(session$ns("flowchart_container"))

    graph
  })
}