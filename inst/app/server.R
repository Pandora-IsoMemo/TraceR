library(TraceR)

shinyServer(function(input, output, session) {
  keys <- TraceR:::.tracer_load_keys()

  state <- mod_working_network_server("working_network")
  sidebar <- mod_sidebar_server(
    "sidebar",
    root_inputs = input,
    unsaved_changes = state$unsaved_changes,
    current_network = state$working_network,
    selected_path = state$selected_path
  )
  table_module <- mod_table_server(
    "table",
    current_network = state$working_network,
    selected_path = state$selected_path,
    private_key = keys$private,
    network_replaced = state$network_replaced
  )
  mod_capsules_server(
    "capsules",
    working_network = state$working_network,
    selected_path = state$selected_path,
    select_path = state$select_path,
    network_replaced = state$network_replaced,
    sidebar = sidebar
  )
  import <- mod_import_server(
    "import",
    working_network = state$working_network,
    selected_path = state$selected_path,
    unsaved_changes = state$unsaved_changes,
    install = state$install,
    sidebar = sidebar,
    table_import = table_module$table_import,
    public_key = keys$public
  )
  mod_network_server(
    "network",
    current_network = state$working_network,
    selected_path = state$selected_path,
    navigate_to = state$navigate_to
  )
  updateInput(input, output, session, uploaded_inputs = import$inputs_to_restore)

  observeEvent(sidebar$capsule_selection(), {
    path <- sidebar$capsule_selection()
    if (!is.null(path)) state$navigate_to(path)
  }, ignoreInit = TRUE)
  observeEvent(sidebar$save_table(), state$save(), ignoreInit = TRUE)
  observeEvent(sidebar$reset_table(), state$request_reset(), ignoreInit = TRUE)
  observeEvent(state$network_replaced(), table_module$scroll_to_top(), ignoreInit = TRUE)
})
