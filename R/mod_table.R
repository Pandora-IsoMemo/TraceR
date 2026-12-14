#' Table module UI
#'
#' Displays a level-specific projection of the canonical network table.
#' Absolute IDs are presented as a read-only Path and editable Local ID.
#'
#' @param id Module ID
#' @return Editable table UI
#' @export
mod_table_ui <- function(id) {
  ns <- NS(id)

  tagList(
    tags$br(),
    fluidRow(
      column(2, actionButton(ns("add_row"), "Add row")),
      column(2, actionButton(ns("delete_row"), "Delete selected row")),
      column(4, uiOutput(ns("optional_column_selector"))),
      column(
        4,
        textInput(ns("optional_column_name"), "New optional column name"),
        actionButton(ns("rename_optional_column"), "Rename column")
      )
    ),
    tags$hr(),
    uiOutput(ns("feedback")),
    uiOutput(ns("validation")),
    DT::DTOutput(ns("table")),
    tags$hr(),
    tags$h4("Subnetwork JSON and current table"),
    fluidRow(
      column(
        3,
        uiOutput(ns("table_download_controls")),
        textInput(ns("table_import_capsule_id"), "New capsule ID for JSON import"),
        DataTools::importUI(ns("table_import"), label = "Import subnetwork JSON as capsule")
      )
    ),
    tags$style(htmltools::HTML("#table-table .dataTables_scrollBody tbody td { height: 1.5em; }")),
    tags$script(htmltools::HTML("
      Shiny.addCustomMessageHandler('traceRScrollTable', function(message) {
        var output = document.getElementById(message.id);
        if (!output) return;
        var api = null;
        if (window.jQuery && jQuery.fn.dataTable) {
          var tableNode = jQuery(output).find('table.dataTable').first();
          if (tableNode.length && jQuery.fn.dataTable.isDataTable(tableNode[0])) {
            api = tableNode.DataTable();
          }
        }
        if (api && message.clear) {
          api.search('').columns().search('').order([]);
          jQuery(output).find('.dataTables_filter input, tfoot input, thead input').val('');
        }
        function scrollTable() {
          var body = output.querySelector('.dataTables_scrollBody');
          if (body) body.scrollTop = message.action === 'bottom' ? body.scrollHeight : 0;
        }
        // replaceData() reloads asynchronously, so scroll on the draw that shows the expected rows
        var expected = message.rows;
        if (!api || typeof expected !== 'number') {
          if (api) api.draw(false);
          scrollTable();
          return;
        }
        var done = false;
        function finish() {
          if (done) return;
          done = true;
          api.off('draw.traceRScroll');
          scrollTable();
          setTimeout(scrollTable, 100);
        }
        api.off('draw.traceRScroll');
        api.on('draw.traceRScroll', function() {
          if (api.rows().count() >= expected) finish();
        });
        api.draw(false);
        setTimeout(finish, 5000);
      });
    "))
  )
}

.tracer_table_export_data <- function(network, path, canonical_rows) {
  path <- .tracer_network_resolve_path(network, path)
  level_rows <- .tracer_network_level_rows(network, path)
  if (is.null(canonical_rows)) canonical_rows <- level_rows
  if (!is.numeric(canonical_rows) || anyNA(canonical_rows) ||
      any(canonical_rows != as.integer(canonical_rows)) ||
      any(!canonical_rows %in% level_rows)) {
    stop("Table export rows must identify records in the selected hierarchy level.", call. = FALSE)
  }
  .tracer_network_data(network)[as.integer(canonical_rows), , drop = FALSE]
}

#' Table module server
#'
#' The module edits a projection of the supplied canonical network. It does
#' not own or retain a mutable level table.
#'
#' @param id Module ID
#' @param current_network Reactive value containing the canonical network
#' @param selected_path Reactive absolute path for the selected level
#' @param private_key Optional RSA private key for signed JSON downloads
#' @param network_replaced Optional reactive counter that increases when the network is replaced
#' @return A list with table import information and a scroll helper
#' @export
mod_table_server <- function(id, current_network, selected_path, private_key = NULL,
                             network_replaced = NULL) {
  moduleServer(id, function(input, output, session) {
    feedback <- reactiveVal(NULL)
    pending_add <- reactiveVal(FALSE)
    draft_row <- reactiveVal(NULL)
    pending_delete <- reactiveVal(NULL)
    pending_edge_operation <- reactiveVal(NULL)
    pending_export <- reactiveVal(NULL)
    table_render_version <- reactiveVal(0L)
    last_table_schema <- reactiveVal(NULL)
    last_draft_path <- reactiveVal(NULL)
    proxy <- DT::dataTableProxy("table", session = session)

    selected_path <- local({
      requested_path <- selected_path
      reactive(.tracer_network_resolve_path(current_network(), requested_path()))
    })
    level_table <- reactive(get_tracer_table(current_network(), selected_path()))

    view_column_keys <- reactive({
      columns <- names(level_table()$data)
      internal_names <- make.unique(
        c(columns, c(".tracer_view_path", ".tracer_view_local_id", ".tracer_view_row")),
        sep = "__"
      )
      offset <- length(columns)
      list(
        path = internal_names[[offset + 1L]],
        local_id = internal_names[[offset + 2L]],
        row = internal_names[[offset + 3L]]
      )
    })

    table_view <- reactive({
      path <- selected_path()
      data <- level_table()$data
      keys <- view_column_keys()
      view <- data.frame(
        stats::setNames(list(rep(paste0(path, "."), nrow(data))), keys$path),
        stats::setNames(
          list(vapply(data$ID, .tracer_network_local_id, character(1))),
          keys$local_id
        ),
        ID = data$ID,
        data[, setdiff(names(data), "ID"), drop = FALSE],
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      names(view) <- c(keys$path, keys$local_id, "ID", setdiff(names(data), "ID"))
      view[[keys$row]] <- .tracer_network_level_rows(current_network(), path)
      if (isTRUE(pending_add())) {
        blank <- as.data.frame(
          stats::setNames(rep(list(""), ncol(view) - 1L), names(view)[-ncol(view)]),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        draft <- draft_row()
        draft_data <- if (is.null(draft)) NULL else draft$data
        draft_id <- if (is.null(draft_data)) "" else draft_data$ID[[1L]]
        blank$ID <- draft_id
        blank[[keys$local_id]] <- if (is.null(draft_data) || .tracer_table_is_missing(draft_id)) {
          ""
        } else {
          .tracer_network_local_id(draft_id)
        }
        if (!is.null(draft_data)) {
          for (field in intersect(setdiff(names(draft_data), "ID"), names(blank))) {
            blank[[field]] <- draft_data[[field]][[1L]]
          }
        }
        blank[[keys$row]] <- NA_integer_
        view <- rbind(view, blank)
      }
      view
    })

    view_column_labels <- reactive({
      columns <- setdiff(names(level_table()$data), "ID")
      columns[columns == "Path"] <- "Path (optional)"
      columns[columns == "Local ID"] <- "Local ID (optional)"
      c("Path", "Local ID", "ID", columns, ".tracer_row")
    })

    request_scroll <- function(action, clear = FALSE, rows = NULL) {
      session$onFlushed(function() {
        session$sendCustomMessage(
          "traceRScrollTable",
          list(id = session$ns("table"), action = action, clear = clear, rows = rows)
        )
      }, once = TRUE)
    }

    output$table <- DT::renderDT({
      table_render_version()
      view <- isolate(table_view())
      labels <- isolate(view_column_labels())
      copy_columns <- c(2L, if (ncol(view) > 5L) seq.int(3L, ncol(view) - 2L))
      DT::datatable(
        view,
        colnames = labels,
        class = "display nowrap",
        rownames = FALSE,
        filter = "top",
        selection = "single",
        editable = list(
          target = "cell",
          disable = list(columns = c(0L, 2L, ncol(view) - 1L))
        ),
        extensions = "Buttons",
        options = list(
          paging = FALSE,
          scrollX = TRUE,
          scrollY = "400px",
          scrollCollapse = FALSE,
          lengthChange = FALSE,
          dom = "Bfrtip",
          buttons = list(list(
            extend = "copyHtml5",
            text = "Copy current table",
            exportOptions = list(
              columns = copy_columns,
              modifier = list(search = "applied", order = "applied", page = "all"),
              format = list(header = DT::JS(sprintf(
                "function(data, column) { return %s[column]; }",
                jsonlite::toJSON(unname(names(view)), auto_unbox = FALSE)
              )))
            )
          )),
          columnDefs = list(
            list(targets = 2L, visible = FALSE),
            list(targets = ncol(view) - 1L, visible = FALSE)
          )
        )
      )
    })

    output$optional_column_selector <- renderUI({
      optional_columns <- setdiff(names(level_table()$data), .tracer_table_required_columns)
      selectInput(session$ns("optional_column"), "Optional column", choices = optional_columns)
    })

    output$feedback <- renderUI({
      message <- feedback()
      if (is.null(message)) return(NULL)
      div(class = paste("alert", paste0("alert-", message$type)), message$text)
    })

    output$validation <- renderUI({
      result <- validate_tracer_network(current_network())
      issues <- c(result$errors$message, result$warnings$message)
      if (length(issues) == 0L) return(NULL)
      tags$div(
        class = if (nrow(result$errors) > 0L) "alert alert-danger" else "alert alert-warning",
        role = "alert",
        tags$strong(if (nrow(result$errors) > 0L) "Network has validation errors" else "Network has warnings"),
        tags$ul(lapply(issues, tags$li))
      )
    })

    restore_view <- function() {
      DT::replaceData(
        proxy, table_view(), rownames = FALSE,
        resetPaging = FALSE, clearSelection = "none"
      )
    }

    observe({
      table_view()
      schema <- list(path = selected_path(), columns = names(level_table()$data))
      previous_schema <- isolate(last_table_schema())
      last_table_schema(schema)
      if (is.null(previous_schema)) return()
      if (!identical(previous_schema, schema)) {
        table_render_version(isolate(table_render_version()) + 1L)
      } else {
        restore_view()
      }
    })

    # selected_path() also invalidates on network edits, so compare the value itself
    observeEvent(selected_path(), {
      if (identical(selected_path(), isolate(last_draft_path()))) return()
      last_draft_path(selected_path())
      # A blank pending row has no draft yet, so it must be cleared on navigation
      draft_row(NULL)
      pending_add(FALSE)
    })

    if (!is.null(network_replaced)) {
      observeEvent(network_replaced(), {
        draft_row(NULL)
        pending_add(FALSE)
      }, ignoreInit = TRUE)
    }

    observeEvent(input$table_cell_edit, {
      edit <- input$table_cell_edit
      view <- table_view()
      row <- edit$row
      column <- edit$col + 1L
      if (row < 1L || row > nrow(view) || column < 1L || column > ncol(view)) return()

      local_id_column <- identical(column, 2L)
      row_key_column <- ncol(view)
      if (column %in% c(1L, 3L, row_key_column)) {
        feedback(list(type = "warning", text = "Edit the Local ID, not the read-only path."))
        restore_view()
        return()
      }
      field <- if (column > 3L) {
        setdiff(names(level_table()$data), "ID")[[column - 3L]]
      } else {
        NULL
      }

      keys <- view_column_keys()
      row_key <- view[[keys$row]][[row]]
      if (is.na(row_key)) {
        network <- current_network()
        network_data <- .tracer_network_data(network)
        draft <- draft_row()
        row_data <- if (is.null(draft)) {
          as.data.frame(
            stats::setNames(rep(list(""), ncol(network_data)), names(network_data)),
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
        } else {
          draft$data
        }

        if (local_id_column) {
          local_id <- .tracer_nfc(edit$value)
          local_error <- .tracer_local_id_error(local_id)
          if (!is.null(local_error)) {
            feedback(list(type = "warning", text = local_error))
            restore_view()
            return()
          }
          row_data$ID <- .tracer_network_join(selected_path(), local_id)
        } else {
          if (.tracer_table_is_missing(row_data$ID[[1L]])) {
            feedback(list(type = "warning", text = "Enter a Local ID before editing the new row."))
            restore_view()
            return()
          }
          row_data[[field]][[1L]] <- edit$value
        }

        local_id <- .tracer_network_local_id(row_data$ID[[1L]])
        existing <- .tracer_network_find_id(network, row_data$ID[[1L]])
        if (length(existing) > 0L) {
          feedback(list(type = "warning", text = paste0("ID '", row_data$ID[[1L]], "' already exists.")))
          restore_view()
          return()
        }
        draft_row(list(path = selected_path(), data = row_data))
        type <- row_data$Type[[1L]]
        if (identical(type, "edge")) {
          if (.tracer_table_is_missing(row_data$From[[1L]]) ||
              .tracer_table_is_missing(row_data$To[[1L]])) {
            feedback(NULL)
            return()
          }
          plan <- tryCatch(
            .tracer_plan_edge_creation(
              network, selected_path(), local_id,
              row_data$From[[1L]], row_data$To[[1L]],
              attributes = row_data[setdiff(names(row_data), "ID")]
            ),
            error = identity
          )
          if (inherits(plan, "error")) {
            feedback(list(type = "warning", text = conditionMessage(plan)))
            restore_view()
            return()
          }
          if (isTRUE(plan$ownership_changed)) {
            pending_edge_operation(list(
              kind = "create", candidate = plan$network, snapshot = network,
              path = selected_path(), old_id = row_data$ID[[1L]], new_id = plan$id,
              old_owner = selected_path(), new_owner = plan$owner
            ))
            showModal(modalDialog(
              title = "Create edge at another hierarchy level?",
              tags$p(
                "The edge ID will change from ", code(row_data$ID[[1L]]),
                " to ", code(plan$id), " and will be listed at ", code(plan$owner), "."
              ),
              footer = tagList(
                actionButton(session$ns("cancel_edge_operation"), "Cancel"),
                actionButton(session$ns("confirm_edge_operation"), "Create edge")
              ),
              easyClose = FALSE
            ))
            return()
          }
          current_network(plan$network)
          pending_add(FALSE)
          draft_row(NULL)
          feedback(NULL)
          return()
        }

        if (!.tracer_table_is_missing(type)) {
          updated <- tryCatch(
            new_tracer_network(rbind(network_data, row_data)),
            error = identity
          )
          if (inherits(updated, "error")) {
            feedback(list(type = "warning", text = conditionMessage(updated)))
            restore_view()
            return()
          }
          current_network(updated)
          pending_add(FALSE)
          draft_row(NULL)
          feedback(NULL)
          return()
        }
        feedback(NULL)
        return()
      }

      network <- current_network()
      canonical_id <- view$ID[[row]]
      if (local_id_column) {
        duplicate_id <- sum(
          !is.na(.tracer_network_data(network)$ID) &
            .tracer_id_key(.tracer_network_data(network)$ID) == .tracer_id_key(canonical_id)
        ) > 1L
        result <- tryCatch(
          rename_tracer_element(network, canonical_id, edit$value, row = row_key),
          error = identity
        )
        if (inherits(result, "error")) {
          feedback(list(type = "warning", text = conditionMessage(result)))
          restore_view()
          return()
        }
        current_network(result)
        local_id <- .tracer_nfc(edit$value)
        feedback(if (duplicate_id) {
          list(
            type = "warning",
            text = "This ID was duplicated. References were left unchanged because their intended target was ambiguous."
          )
        } else if (grepl("_", local_id, fixed = TRUE)) {
          list(type = "warning", text = "A single underscore is allowed and is also used in IDs generated by capsule collapsing.")
        } else NULL)
        return()
      }

      if (identical(field, "Type") &&
          (identical(.tracer_network_data(network)$Type[[row_key]], "capsule") ||
           identical(edit$value, "capsule"))) {
        feedback(list(type = "warning", text = "Create or remove capsules using the capsule controls."))
        restore_view()
        return()
      }

      table <- level_table()
      level_row <- match(row_key, .tracer_network_level_rows(network, selected_path()))
      if (identical(.tracer_network_data(network)$Type[[row_key]], "edge") &&
          field %in% c("From", "To")) {
        from <- if (identical(field, "From")) edit$value else table$data$From[[level_row]]
        to <- if (identical(field, "To")) edit$value else table$data$To[[level_row]]
        plan <- tryCatch(
          .tracer_plan_edge_update(network, row_key, from, to),
          error = identity
        )
        if (inherits(plan, "error")) {
          feedback(list(type = "warning", text = conditionMessage(plan)))
          restore_view()
          return()
        }
        if (isTRUE(plan$ownership_changed)) {
          pending_edge_operation(list(
            kind = "edit", candidate = plan$network, snapshot = network,
            path = selected_path(), old_id = plan$old_id, new_id = plan$id,
            old_owner = plan$old_owner, new_owner = plan$owner
          ))
          showModal(modalDialog(
            title = "Move edge to another hierarchy level?",
            tags$p(
              "The edge ID will change from ", code(plan$old_id),
              " to ", code(plan$id), " and it will be listed at ", code(plan$owner), "."
            ),
            footer = tagList(
              actionButton(session$ns("cancel_edge_operation"), "Cancel"),
              actionButton(session$ns("confirm_edge_operation"), "Move edge")
            ),
            easyClose = FALSE
          ))
          return()
        }
        current_network(plan$network)
        feedback(NULL)
        return()
      }
      table$data[[field]][[level_row]] <- edit$value
      updated <- tryCatch(
        set_tracer_table(network, selected_path(), new_tracer_table(table$data)),
        error = identity
      )
      if (inherits(updated, "error")) {
        feedback(list(type = "warning", text = conditionMessage(updated)))
        restore_view()
      } else {
        current_network(updated)
        feedback(NULL)
      }
    })

    observeEvent(input$add_row, {
      pending_add(TRUE)
      draft_row(NULL)
      feedback(NULL)
      request_scroll("bottom", clear = TRUE, rows = nrow(table_view()))
    })

    observeEvent(input$confirm_edge_operation, {
      pending <- .tracer_take_pending(pending_edge_operation)
      if (is.null(pending)) return()
      if (!tracer_network_data_identical(current_network(), pending$snapshot) ||
          !identical(selected_path(), pending$path)) {
        if (identical(pending$kind, "create")) {
          pending_add(FALSE)
          draft_row(NULL)
        }
        feedback(list(type = "warning", text = "The network changed. Review the edge operation again."))
        restore_view()
        return()
      }
      current_network(pending$candidate)
      if (identical(pending$kind, "create")) {
        pending_add(FALSE)
        draft_row(NULL)
      }
      feedback(list(
        type = "info",
        text = paste0("Edge ", pending$new_id, " is now listed at ", pending$new_owner, ".")
      ))
      restore_view()
    }, ignoreInit = TRUE)

    observeEvent(input$cancel_edge_operation, {
      pending <- .tracer_take_pending(pending_edge_operation)
      if (!is.null(pending) && identical(pending$kind, "create")) {
        pending_add(FALSE)
        draft_row(NULL)
      }
      feedback(NULL)
      restore_view()
    }, ignoreInit = TRUE)

    observeEvent(input$delete_row, {
      selected <- input$table_rows_selected
      view <- table_view()
      row_key <- view_column_keys()$row
      if (length(selected) != 1L || selected < 1L || selected > nrow(view)) return()
      row <- selected[[1L]]
      if (is.na(view[[row_key]][[row]])) {
        pending_add(FALSE)
        draft_row(NULL)
        return()
      }
      network <- current_network()
      canonical_id <- view$ID[[row]]
      type <- .tracer_network_data(network)$Type[[view[[row_key]][[row]]]]
      if (identical(type, "capsule")) {
        feedback(list(type = "warning", text = "Delete capsules using the capsule controls."))
        return()
      }
      if (identical(type, "node")) {
        plan <- tracer_network_delete_plan(
          network, canonical_id, row = view[[row_key]][[row]]
        )
        pending_delete(list(network = network, plan = plan))
        showModal(modalDialog(
          title = "Delete node and affected edges?",
          tags$p("The following elements will be deleted:"),
          tags$ul(lapply(plan$deleted_ids, tags$li)),
          tags$p(paste(nrow(plan$removed_edges), "affected edges will also be removed:")),
          if (nrow(plan$removed_edges) > 0L) {
            .tracer_report_table(plan$removed_edges, c(id = "Edge ID", from = "From", to = "To"))
          },
          footer = tagList(
            actionButton(session$ns("cancel_delete"), "Cancel"),
            actionButton(session$ns("confirm_delete"), "Delete", class = "btn-warning")
          ),
          easyClose = FALSE
        ))
        return()
      }
      data <- .tracer_network_data(network)
      current_network(new_tracer_network(data[-view[[row_key]][[row]], , drop = FALSE]))
    })

    observeEvent(input$confirm_delete, {
      pending <- .tracer_take_pending(pending_delete)
      if (is.null(pending)) return()
      if (!identical(current_network(), pending$network)) {
        showNotification("The network changed. Review the deletion again.", type = "warning")
        return()
      }
      current_network(remove_tracer_element(
        current_network(), pending$plan$id, row = pending$plan$row
      ))
      feedback(NULL)
    }, ignoreInit = TRUE)

    observeEvent(input$cancel_delete, {
      .tracer_take_pending(pending_delete)
    }, ignoreInit = TRUE)

    observeEvent(input$rename_optional_column, {
      data <- .tracer_network_data(current_network())
      optional_columns <- setdiff(names(data), .tracer_table_required_columns)
      old_name <- input$optional_column
      new_name <- input$optional_column_name
      if (is.null(old_name) || !old_name %in% optional_columns) {
        feedback(list(type = "warning", text = "Select an optional column to rename."))
        return()
      }
      if (is.null(new_name) || !nzchar(trimws(new_name))) {
        feedback(list(type = "warning", text = "Column names cannot be empty."))
        return()
      }
      if (new_name %in% setdiff(names(data), old_name)) {
        feedback(list(type = "warning", text = "Column names must be unique."))
        return()
      }
      names(data)[match(old_name, names(data))] <- new_name
      # Keep an in-progress draft row aligned with the renamed schema
      draft <- draft_row()
      if (!is.null(draft) && old_name %in% names(draft$data)) {
        names(draft$data)[match(old_name, names(draft$data))] <- new_name
        draft_row(draft)
      }
      current_network(new_tracer_network(data))
      feedback(NULL)
    })

    output$table_download_controls <- renderUI({
      plan <- tryCatch(
        .tracer_network_subnetwork_plan(current_network(), selected_path()),
        error = identity
      )
      if (inherits(plan, "error")) {
        return(tagList(
          tags$div(class = "alert alert-danger", conditionMessage(plan)),
          downloadButton(session$ns("download_csv"), "Download Table (CSV)", style = "width: 100%;")
        ))
      }
      json_controls <- if (nrow(plan$excluded_edges) > 0L) {
        list(actionButton(
          session$ns("prepare_subnetwork_export"),
          "Download Subnetwork (JSON)",
          width = "100%"
        ))
      } else {
        list(downloadButton(
          session$ns("download_subnetwork"),
          "Download Subnetwork (JSON)",
          style = "width: 100%;"
        ))
      }
      controls <- c(
        json_controls,
        list(tags$br(), tags$br()),
        if (nrow(plan$excluded_edges) == 0L && !is.null(private_key)) {
          list(downloadButton(
            session$ns("download_signed_subnetwork"),
            "Download Signed Subnetwork JSON",
            style = "width: 100%;"
          ))
        },
        list(
          downloadButton(session$ns("download_csv"), "Download Table (CSV)", style = "width: 100%;")
        )
      )
      tagList(controls)
    })

    # The download must start before the modal is hidden
    close_modal_js <- "setTimeout(function() { $('#shiny-modal').modal('hide'); }, 300);"

    observeEvent(input$prepare_subnetwork_export, {
      plan <- tryCatch(
        .tracer_network_subnetwork_plan(current_network(), selected_path()),
        error = identity
      )
      if (inherits(plan, "error")) {
        feedback(list(type = "danger", text = conditionMessage(plan)))
        return()
      }
      if (nrow(plan$excluded_edges) == 0L) return()
      pending_export(list(
        plan = plan,
        network = current_network(),
        path = selected_path()
      ))
      excluded <- plan$excluded_edges
      showModal(modalDialog(
        title = "Export a self-contained subnetwork?",
        tags$p(
          "The JSON will contain this hierarchy level and its descendants. ",
          "The following external connections will not be included:"
        ),
        tags$table(
          class = "table table-condensed table-striped",
          tags$thead(tags$tr(
            tags$th("Edge ID"), tags$th("From"), tags$th("To")
          )),
          tags$tbody(lapply(seq_len(nrow(excluded)), function(row) {
            tags$tr(
              tags$td(excluded$id[[row]]),
              tags$td(excluded$from[[row]]),
              tags$td(excluded$to[[row]])
            )
          }))
        ),
        tags$p("The working network will not be changed."),
        footer = tagList(
          actionButton(session$ns("cancel_subnetwork_export"), "Cancel"),
          downloadButton(
            session$ns("download_subnetwork_confirm"), "Confirm and download",
            onclick = close_modal_js
          ),
          if (!is.null(private_key)) downloadButton(
            session$ns("download_signed_subnetwork_confirm"),
            "Confirm and download signed JSON",
            onclick = close_modal_js
          )
        ),
        easyClose = FALSE
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$cancel_subnetwork_export, {
      pending_export(NULL)
      removeModal()
    }, ignoreInit = TRUE)

    subnetwork_export <- function(signed = FALSE, confirmed = FALSE, file) {
      pending <- pending_export()
      if (isTRUE(confirmed)) {
        if (is.null(pending) ||
            !tracer_network_data_identical(current_network(), pending$network) ||
            !identical(selected_path(), pending$path)) {
          showNotification("The network changed. Prepare the subnetwork export again.", type = "warning")
          stop("The network changed after export confirmation.", call. = FALSE)
        }
        plan <- pending$plan
      } else {
        plan <- .tracer_network_subnetwork_plan(current_network(), selected_path())
        if (nrow(plan$excluded_edges) > 0L) {
          showNotification("Confirm the excluded connections before downloading this subnetwork.", type = "warning")
          stop("Subnetwork export requires confirmation.", call. = FALSE)
        }
      }
      table <- new_tracer_table(plan$network$data)
      payload <- if (isTRUE(signed)) {
        tracer_table_to_signed_json(table, private_key)
      } else {
        tracer_table_to_json(table)
      }
      writeBin(charToRaw(enc2utf8(payload)), file)
    }

    output$download_subnetwork <- downloadHandler(
      filename = function() "subnetwork.json",
      content = function(file) subnetwork_export(file = file)
    )
    output$download_subnetwork_confirm <- downloadHandler(
      filename = function() "subnetwork.json",
      content = function(file) subnetwork_export(confirmed = TRUE, file = file)
    )
    output$download_signed_subnetwork <- downloadHandler(
      filename = function() "subnetwork-signed.json",
      content = function(file) subnetwork_export(signed = TRUE, file = file)
    )
    output$download_signed_subnetwork_confirm <- downloadHandler(
      filename = function() "subnetwork-signed.json",
      content = function(file) subnetwork_export(signed = TRUE, confirmed = TRUE, file = file)
    )
    output$download_csv <- downloadHandler(
      filename = function() "table.csv",
      content = function(file) {
        view <- table_view()
        keys <- view_column_keys()
        rows <- input$table_rows_all
        if (is.null(rows)) rows <- seq_len(nrow(view))
        rows <- as.integer(rows)
        rows <- rows[!is.na(rows) & rows >= 1L & rows <= nrow(view)]
        canonical_rows <- view[[keys$row]][rows]
        canonical_rows <- canonical_rows[!is.na(canonical_rows)]
        export_data <- .tracer_table_export_data(
          current_network(), selected_path(), canonical_rows
        )
        utils::write.csv(
          .tracer_table_csv_safe(export_data),
          file,
          row.names = FALSE,
          na = "",
          fileEncoding = "UTF-8"
        )
      }
    )

    imported_table_json <- DataTools::importServer(
      "table_import",
      title = "Import Subnetwork JSON as Capsule",
      importType = "list",
      defaultSource = "file",
      ckanFileTypes = "json",
      options = DataTools::importOptions(rPackageName = config()[["rPackageName"]])
    )
    table_import_request <- reactiveVal(0L)
    observeEvent(input[["table_import-accept"]], {
      session$onFlushed(function() {
        table_import_request(isolate(table_import_request()) + 1L)
      }, once = TRUE)
    }, ignoreInit = TRUE)
    table_import <- reactive({
      request_id <- table_import_request()
      req(request_id > 0L)
      imported <- isolate(imported_table_json())
      req(length(imported) > 0L)
      list(
        request_id = request_id,
        data = imported,
        capsule_id = isolate(input$table_import_capsule_id)
      )
    })

    list(
      scroll_to_top = function() request_scroll("top"),
      table_import = table_import,
      table_import_request_id = reactive(table_import_request())
    )
  })
}
