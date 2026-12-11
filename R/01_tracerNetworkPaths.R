.tracer_network_root <- "Root"

.tracer_id_key <- function(x) {
  stringi::stri_trans_casefold(stringi::stri_trans_nfc(enc2utf8(x)))
}

.tracer_id_equal <- function(x, y) {
  identical(.tracer_id_key(x), .tracer_id_key(y))
}

.tracer_nfc <- function(x) {
  stringi::stri_trans_nfc(enc2utf8(x))
}

.tracer_network_valid_path <- function(path, allow_root = TRUE) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) return(FALSE)
  if (identical(path, "") && allow_root) return(TRUE)
  if (identical(path, .tracer_network_root)) return(allow_root)
  if (!startsWith(path, paste0(.tracer_network_root, ".")) || endsWith(path, ".")) {
    return(FALSE)
  }
  parts <- strsplit(path, ".", fixed = TRUE)[[1]]
  identical(parts[[1L]], .tracer_network_root) &&
    length(parts) > 1L &&
    all(vapply(parts[-1L], function(part) {
      is.null(.tracer_local_id_error(part)) &&
        is.null(.tracer_capsule_id_error(part))
    }, logical(1)))
}

.tracer_network_normalize_path <- function(path) {
  if (identical(path, "")) .tracer_network_root else .tracer_nfc(path)
}

.tracer_absolute_id_error <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !startsWith(id, paste0(.tracer_network_root, ".")) || endsWith(id, ".")) {
    return("Absolute IDs must start with 'Root.' and contain a local ID.")
  }
  components <- strsplit(id, ".", fixed = TRUE)[[1]]
  if (!identical(components[[1L]], .tracer_network_root) || length(components) < 2L) {
    return("Absolute IDs must start with the fixed 'Root.' prefix.")
  }
  for (component in components[-1L]) {
    message <- .tracer_local_id_error(component)
    if (!is.null(message)) return(message)
  }
  NULL
}

.tracer_network_owner <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !startsWith(id, paste0(.tracer_network_root, "."))) {
    return(NA_character_)
  }
  last_dot <- max(gregexpr(".", id, fixed = TRUE)[[1L]])
  if (last_dot <= nchar(.tracer_network_root)) {
    return(.tracer_network_root)
  }
  substring(id, 1L, last_dot - 1L)
}

.tracer_network_path_components <- function(path) {
  strsplit(path, ".", fixed = TRUE)[[1L]]
}

.tracer_network_lca <- function(left, right) {
  left_parts <- .tracer_network_path_components(left)
  right_parts <- .tracer_network_path_components(right)
  common <- min(length(left_parts), length(right_parts))
  different <- which(left_parts[seq_len(common)] != right_parts[seq_len(common)])
  shared <- if (length(different) == 0L) {
    common
  } else {
    different[[1L]] - 1L
  }
  if (shared < 1L) return(NA_character_)
  paste(left_parts[seq_len(shared)], collapse = ".")
}

.tracer_network_is_same_or_descendant <- function(id, ancestor) {
  id_key <- .tracer_id_key(id)
  ancestor_key <- .tracer_id_key(ancestor)
  identical(id_key, ancestor_key) || startsWith(id_key, paste0(ancestor_key, "."))
}

.tracer_network_endpoint_owner <- function(network, reference) {
  if (.tracer_table_is_missing(reference) || !is.character(reference) ||
      length(reference) != 1L) {
    return(NULL)
  }
  rows <- .tracer_network_find_id(network, reference)
  if (length(rows) != 1L) return(NULL)
  data <- .tracer_network_data(network)
  row <- rows[[1L]]
  type <- data$Type[[row]]
  if (is.na(type) || !type %in% c("node", "capsule")) return(NULL)
  list(
    id = data$ID[[row]],
    type = type,
    owner = .tracer_network_owner(data$ID[[row]])
  )
}

.tracer_network_edge_owner <- function(network, from, to) {
  source <- .tracer_network_endpoint_owner(network, from)
  target <- .tracer_network_endpoint_owner(network, to)
  if (is.null(source) || is.null(target)) {
    return(list(owner = NULL, error = "Both edge endpoints must identify existing nodes or capsules."))
  }

  capsule_is_ancestor <- (identical(source$type, "capsule") &&
    .tracer_network_is_same_or_descendant(target$id, source$id)) ||
    (identical(target$type, "capsule") &&
      .tracer_network_is_same_or_descendant(source$id, target$id))
  if (capsule_is_ancestor &&
      !.tracer_id_equal(source$id, target$id)) {
    return(list(
      owner = NULL,
      error = "An edge cannot connect a capsule to one of its descendants."
    ))
  }

  list(
    owner = .tracer_network_lca(source$owner, target$owner),
    error = NULL
  )
}

.tracer_network_local_id <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id)) return(NA_character_)
  substring(id, max(gregexpr(".", id, fixed = TRUE)[[1L]]) + 1L)
}

.tracer_network_join <- function(parent_path, local_id) {
  parent_path <- .tracer_network_normalize_path(parent_path)
  paste(parent_path, local_id, sep = ".")
}

.tracer_network_parent_path <- function(path) {
  components <- strsplit(path, ".", fixed = TRUE)[[1]]
  if (length(components) <= 2L) "Root" else paste(components[-length(components)], collapse = ".")
}

# Nearest existing ancestor of `path`, falling back to the root.
.tracer_network_nearest_path <- function(path, paths) {
  while (!path %in% paths && !identical(path, "Root")) {
    path <- if (grepl(".", path, fixed = TRUE)) {
      sub("\\.[^.]*$", "", path)
    } else {
      "Root"
    }
  }
  path
}
