app_rows <- function(ids, types, from = "", to = "") {
  data <- new_tracer_table()$data[rep(1L, length(ids)), , drop = FALSE]
  data[] <- ""
  data$ID <- ids
  data$Type <- types
  data$From <- from
  data$To <- to
  data
}

app_network <- function() {
  new_tracer_network(app_rows(
    c("Root.N1", "Root.N2", "Root.E1", "Root.C1", "Root.C1.N1"),
    c("node", "node", "edge", "capsule", "node"),
    from = c("", "", "Root.N1", "", ""), to = c("", "", "Root.N2", "", "")
  ))
}
