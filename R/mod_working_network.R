#' Working network module server
#'
#' Owns the working and saved network, the selected hierarchy level, and the
#' Save, Reset and navigation flows (including their confirmation dialogs).
#'
#' @param id Module ID
#' @return A list with the reactive state (`working_network`, `saved_network`,
#'   `selected_path`, `unsaved_changes`, `network_replaced`) and the actions
#'   `select_path()`, `navigate_to()`, `save()`, `request_reset()` and `install()`.
#'   `network_replaced()` increases whenever the working network is replaced
#'   wholesale (Reset or install), so other modules can drop stale state.
#' @export
mod_working_network_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    initial_network <- new_tracer_network()
    working_network <- reactiveVal(initial_network)
    saved_network <- reactiveVal(initial_network)
    selected_path <- reactiveVal(.tracer_network_root)
    network_replaced <- reactiveVal(0L)
    pending_navigation <- reactiveVal(NULL)
    unsaved_changes <- reactive({
      !tracer_network_data_identical(working_network(), saved_network())
    })

    bump_replaced <- function() network_replaced(network_replaced() + 1L)

    select_path <- function(path) {
      if (!path %in% tracer_network_paths(working_network())) {
        stop("The selected capsule no longer exists.", call. = FALSE)
      }
      selected_path(path)
    }

    save <- function() {
      check <- .tracer_save_check(working_network())
      if (!check$ok) {
        .tracer_show_messages("Cannot save invalid network", check$errors, "error")
        return(FALSE)
      }
      saved_network(working_network())
      if (length(check$warnings) > 0L) {
        .tracer_show_messages(
          "Network saved with unresolved references",
          c("Unresolved references:", check$warnings),
          "warning"
        )
      } else {
        .tracer_show_messages("Network saved", "Saved for this session.", "success")
      }
      TRUE
    }

    reset <- function() {
      restored <- saved_network()
      working_network(restored)
      selected_path(.tracer_reset_target(restored, selected_path()))
      bump_replaced()
      invisible(TRUE)
    }

    install <- function(network, path) {
      working_network(network)
      selected_path(path)
      bump_replaced()
    }

    request_reset <- function() {
      if (!isTRUE(unsaved_changes())) return(invisible(NULL))
      showModal(.tracer_confirm_modal(
        "Discard unsaved changes?",
        tags$p("The complete working network will be restored from its last Save."),
        cancel_id = session$ns("cancel_table_reset"),
        confirm_id = session$ns("confirm_table_reset"),
        confirm_label = "Reset"
      ))
    }

    observeEvent(input$confirm_table_reset, {
      removeModal()
      reset()
    }, ignoreInit = TRUE)
    observeEvent(input$cancel_table_reset, removeModal(), ignoreInit = TRUE)

    navigate_to <- function(path) {
      if (identical(path, selected_path())) return(invisible(NULL))
      if (!isTRUE(unsaved_changes())) {
        select_path(path)
        return(invisible(NULL))
      }
      pending_navigation(path)
      showModal(modalDialog(
        title = "Unsaved changes",
        tags$p(
          "Save or Reset the working network, or navigate and keep the unsaved edits ",
          "(for example, to repair invalid content in another level)."
        ),
        footer = tagList(
          actionButton(session$ns("cancel_navigation"), "Cancel"),
          actionButton(session$ns("keep_navigation"), "Navigate, keep edits"),
          actionButton(session$ns("discard_navigation"), "Reset and navigate", class = "btn-warning"),
          actionButton(session$ns("save_navigation"), "Save and navigate", class = "btn-primary")
        ),
        easyClose = FALSE
      ))
      invisible(NULL)
    }

    take_pending_navigation <- function() {
      path <- pending_navigation()
      removeModal()
      pending_navigation(NULL)
      path
    }

    navigate_if_exists <- function(path, message) {
      if (!is.null(path) && path %in% tracer_network_paths(working_network())) {
        select_path(path)
      } else {
        .tracer_show_messages("Navigation cancelled", message, "warning")
      }
    }

    observeEvent(input$save_navigation, {
      path <- take_pending_navigation()
      if (is.null(path) || !isTRUE(save())) return()
      navigate_if_exists(path, "The target capsule no longer exists.")
    }, ignoreInit = TRUE)

    observeEvent(input$discard_navigation, {
      path <- take_pending_navigation()
      reset()
      navigate_if_exists(path, "The target capsule no longer exists after Reset.")
    }, ignoreInit = TRUE)

    observeEvent(input$keep_navigation, {
      navigate_if_exists(take_pending_navigation(), "The target capsule no longer exists.")
    }, ignoreInit = TRUE)

    observeEvent(input$cancel_navigation, take_pending_navigation(), ignoreInit = TRUE)

    list(
      working_network = working_network,
      saved_network = saved_network,
      selected_path = selected_path,
      unsaved_changes = unsaved_changes,
      network_replaced = network_replaced,
      select_path = select_path,
      navigate_to = navigate_to,
      save = save,
      request_reset = request_reset,
      install = install
    )
  })
}
