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
    tags$h4("Table JSON and CSV"),
    fluidRow(
      column(
        3,
        uiOutput(ns("table_download_controls")),
        DataTools::importUI(ns("table_import"), label = "Import JSON")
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

#' Table module server
#'
#' The module edits a projection of the supplied canonical network. It does
#' not own or retain a mutable level table.
#'
#' @param id Module ID
#' @param current_network Reactive value containing the canonical network
#' @param selected_path Reactive absolute path for the selected level
#' @param private_key Optional RSA private key for signed JSON downloads
#' @return A list with table import information and a scroll helper
#' @export
mod_table_server <- function(id, current_network, selected_path, private_key = NULL) {
  moduleServer(id, function(input, output, session) {
    feedback <- reactiveVal(NULL)
    pending_add <- reactiveVal(FALSE)
    pending_delete <- reactiveVal(NULL)
    table_render_version <- reactiveVal(0L)
    last_table_schema <- reactiveVal(NULL)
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
        blank$ID <- ""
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
            text = "Copy canonical table",
            exportOptions = list(
              columns = copy_columns,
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
        if (!local_id_column) {
          feedback(list(type = "warning", text = "Enter a Local ID before editing the new row."))
          restore_view()
          return()
        }
        local_id <- .tracer_nfc(edit$value)
        local_error <- .tracer_local_id_error(local_id)
        if (!is.null(local_error)) {
          feedback(list(type = "warning", text = local_error))
          restore_view()
          return()
        }
        network <- current_network()
        data <- .tracer_network_data(network)
        row_data <- as.data.frame(
          stats::setNames(rep(list(""), ncol(data)), names(data)),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        row_data$ID <- .tracer_network_join(selected_path(), local_id)
        if (length(.tracer_network_find_id(network, row_data$ID)) > 0L) {
          feedback(list(
            type = "warning",
            text = paste0("ID '", row_data$ID, "' already exists.")
          ))
          restore_view()
          return()
        }
        updated <- tryCatch(new_tracer_network(rbind(data, row_data)), error = identity)
        if (inherits(updated, "error")) {
          feedback(list(type = "warning", text = conditionMessage(updated)))
          restore_view()
          return()
        }
        current_network(updated)
        pending_add(FALSE)
        feedback(if (grepl("_", local_id, fixed = TRUE)) {
          list(type = "warning", text = "A single underscore is allowed and is also used in IDs generated by capsule collapsing.")
        } else NULL)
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
      feedback(NULL)
      request_scroll("bottom", clear = TRUE, rows = nrow(table_view()))
    })

    observeEvent(input$delete_row, {
      selected <- input$table_rows_selected
      view <- table_view()
      row_key <- view_column_keys()$row
      if (length(selected) != 1L || selected < 1L || selected > nrow(view)) return()
      row <- selected[[1L]]
      if (is.na(view[[row_key]][[row]])) {
        pending_add(FALSE)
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
            tags$ul(lapply(plan$removed_edges$id, tags$li))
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
      removeModal()
      pending <- pending_delete()
      pending_delete(NULL)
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
      pending_delete(NULL)
      removeModal()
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
      current_network(new_tracer_network(data))
      feedback(NULL)
    })

    output$table_download_controls <- renderUI({
      buttons <- list(
        downloadButton(session$ns("download_table"), "Download JSON", style = "width: 100%;"),
        tags$br(), tags$br(),
        downloadButton(session$ns("download_csv"), "Download CSV", style = "width: 100%;")
      )
      if (!is.null(private_key)) {
        buttons <- c(buttons, list(
          tags$br(), tags$br(),
          downloadButton(session$ns("download_signed_table"), "Download Signed JSON", style = "width: 100%;")
        ))
      }
      tagList(buttons)
    })

    export_table <- function() {
      network <- current_network()
      table <- get_tracer_table(network, selected_path())
      rows <- .tracer_network_level_rows(network, selected_path())
      validation <- validate_tracer_network(network)
      validation <- lapply(validation, function(issues) {
        issues[is.na(issues$row) | issues$row %in% rows, , drop = FALSE]
      })
      if (nrow(validation$errors) > 0L) {
        showNotification(
          paste(c("Cannot export an invalid network table:", validation$errors$message), collapse = "\n"),
          type = "error", duration = NULL
        )
        stop("Network table has validation errors.", call. = FALSE)
      }
      if (nrow(validation$warnings) > 0L) {
        showNotification(
          paste(c("Unresolved edge references:", validation$warnings$message), collapse = "\n"),
          type = "warning", duration = NULL
        )
      }
      table
    }

    output$download_table <- downloadHandler(
      filename = function() "data.json",
      content = function(file) {
        writeBin(charToRaw(enc2utf8(tracer_table_to_json(export_table()))), file)
      }
    )
    output$download_signed_table <- downloadHandler(
      filename = function() "data-signed.json",
      content = function(file) {
        writeBin(charToRaw(enc2utf8(
          tracer_table_to_signed_json(export_table(), private_key)
        )), file)
      }
    )
    output$download_csv <- downloadHandler(
      filename = function() "data.csv",
      content = function(file) {
        utils::write.csv(.tracer_table_csv_safe(export_table()$data), file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      }
    )

    imported_table_json <- DataTools::importServer(
      "table_import",
      title = "Import Network Table",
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
      list(request_id = request_id, data = imported)
    })

    list(
      scroll_to_top = function() request_scroll("top"),
      table_import = table_import,
      table_import_request_id = reactive(table_import_request())
    )
  })
}
