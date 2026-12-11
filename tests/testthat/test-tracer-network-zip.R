make_zip_test_table <- function(id = NULL, type = NULL, label = NULL) {
  data <- new_tracer_table()$data
  if (!is.null(id)) {
    data[1, ] <- ""
    data$ID[1] <- if (startsWith(id, "Root.")) id else paste0("Root.", id)
    data$Label[1] <- if (is.null(label)) id else label
    data$Type[1] <- type
  }
  new_tracer_table(data)
}

make_zip_test_network <- function() {
  network <- new_tracer_network()
  network <- add_tracer_capsule(network, "Root", "Top")
  network <- add_tracer_capsule(network, "Root.Top", "Nested")
  leaf <- make_zip_test_table("Root.Top.Nested.N1", "node", "Unicode café")
  set_tracer_table(network, "Root.Top.Nested", leaf)
}

make_zip_test_wide_network <- function(capsule_count) {
  ids <- sprintf("Root.C%03d", seq_len(capsule_count))
  root_data <- new_tracer_table()$data
  root_data <- root_data[rep(NA_integer_, capsule_count), , drop = FALSE]
  root_data[] <- ""
  root_data$ID <- ids
  root_data$Type <- "capsule"
  new_tracer_network(root_data)
}

make_zip_test_deep_network <- function(depth, ids = sprintf("C%03d", seq_len(depth))) {
  absolute_ids <- vapply(seq_len(depth), function(index) {
    paste(c("Root", ids[seq_len(index)]), collapse = ".")
  }, character(1))
  data <- new_tracer_table()$data[rep(NA_integer_, depth), , drop = FALSE]
  data[] <- ""
  data$ID <- absolute_ids
  data$Type <- "capsule"
  new_tracer_network(data)
}

make_zip_entry_fixture <- function(filenames, types = rep("file", length(filenames))) {
  archive <- tempfile(fileext = ".zip")
  withr::defer(unlink(archive), envir = parent.frame())
  uint <- function(values, size) {
    as.raw(unlist(lapply(values, function(value) {
      floor(value / 256^(seq_len(size) - 1L)) %% 256
    })))
  }
  modes <- c(file = "100644", directory = "040755", symlink = "120777", FIFO = "010644")
  local_entries <- raw()
  directory <- raw()

  # Empty stored entries allow malformed metadata without filesystem-specific
  # symlink support or ZIP tools that normalize unsafe and duplicate paths.
  for (index in seq_along(filenames)) {
    filename <- charToRaw(enc2utf8(filenames[index]))
    offset <- length(local_entries)
    local_entries <- c(
      local_entries,
      uint(0x04034b50, 4L),
      uint(c(20, 0, 0, 0, 0), 2L),
      uint(c(0, 0, 0), 4L),
      uint(c(length(filename), 0), 2L),
      filename
    )
    directory <- c(
      directory,
      uint(0x02014b50, 4L),
      uint(c(0x0314, 20, 0, 0, 0, 0), 2L),
      uint(c(0, 0, 0), 4L),
      uint(c(length(filename), 0, 0, 0, 0), 2L),
      uint(strtoi(modes[[types[index]]], base = 8L) * 65536, 4L),
      uint(offset, 4L),
      filename
    )
  }
  writeBin(c(
    local_entries,
    directory,
    uint(0x06054b50, 4L),
    uint(c(0, 0, length(filenames), length(filenames)), 2L),
    uint(c(length(directory), length(local_entries)), 4L),
    uint(0, 2L)
  ), archive)
  archive
}

test_that("whole-network ZIP export and import preserve nested tables", {
  network <- make_zip_test_network()
  archive <- tempfile(fileext = ".zip")

  expect_identical(tracer_network_to_zip(network, archive), archive)
  expect_true(file.exists(archive))
  entries <- zip::zip_list(archive)
  expect_true("network/data.json" %in% entries$filename)
  file_entries <- entries[entries$type == "file", ]
  expect_gt(nrow(file_entries), 0L)
  expect_equal(file_entries$compressed_size, file_entries$uncompressed_size)

  imported <- tracer_network_from_zip(archive)
  expect_true(tracer_network_data_identical(imported, network))
  expect_setequal(tracer_network_paths(imported), tracer_network_paths(network))
  expect_equal(nrow(validate_tracer_network(imported)$errors), 0L)
})

test_that("ZIP round trips preserve cross-level endpoints in their owner tables", {
  data <- new_tracer_table()$data
  data <- data[rep(1L, 6L), , drop = FALSE]
  data[] <- ""
  data$ID <- c("Root.N0", "Root.C1", "Root.C1.N1", "Root.C1.N2", "Root.E1", "Root.C1.E1")
  data$Type <- c("node", "capsule", "node", "node", "edge", "edge")
  data$From <- c("", "", "", "", "Root.N0", "Root.C1.N1")
  data$To <- c("", "", "", "", "Root.C1.N1", "Root.C1.N2")
  network <- new_tracer_network(data)
  archive <- tempfile(fileext = ".zip")

  tracer_network_to_zip(network, archive)
  imported <- tracer_network_from_zip(archive)

  expect_true(tracer_network_data_identical(imported, network))
  expect_identical(
    get_tracer_table(imported, "Root")$data$To[
      get_tracer_table(imported, "Root")$data$ID == "Root.E1"
    ],
    "Root.C1.N1"
  )
  rebased <- import_tracer_network_as_capsule(new_tracer_network(), "Root", "Wrap", imported)
  expect_identical(
    rebased$data$To[rebased$data$ID == "Root.Wrap.E1"],
    "Root.Wrap.C1.N1"
  )
  expect_identical(
    rebased$data$From[rebased$data$ID == "Root.Wrap.C1.E1"],
    "Root.Wrap.C1.N1"
  )
})

test_that("whole-network ZIP export rejects networks beyond app import limits", {
  archive <- tempfile(fileext = ".zip")

  expect_error(
    tracer_network_to_zip(make_zip_test_wide_network(500L), archive),
    "1,002 ZIP entries"
  )
  expect_false(file.exists(archive))

  expect_error(
    tracer_network_to_zip(make_zip_test_deep_network(65L), archive),
    "nesting depth 65"
  )
  expect_false(file.exists(archive))

  oversized_table <- make_zip_test_table(
    "N1",
    "node",
    strrep("x", 10 * 1024^2)
  )
  expect_error(
    tracer_network_to_zip(new_tracer_network(oversized_table), archive),
    "exceeding the app import limit of 10,485,760 bytes"
  )
  expect_false(file.exists(archive))
})

test_that("ZIP export checks full UTF-8 paths before creating directories", {
  skip_on_os("windows")
  temporary_root <- tempfile("tracer-network-export-")
  archive <- tempfile(fileext = ".zip")
  directory_calls <- 0L
  network_for_path_size <- function(size) {
    remaining <- size - nchar(
      enc2utf8(file.path(temporary_root, "network", "data.json")),
      type = "bytes"
    ) - 1L
    ids <- character()
    while (remaining > 240L) {
      ids <- c(ids, strrep("x", 240L))
      remaining <- remaining - 241L
    }
    ids <- c(ids, strrep("x", remaining))
    ids[[1L]] <- paste0("\u00e9", substring(ids[[1L]], 3L))
    make_zip_test_deep_network(length(ids), ids)
  }

  accepted <- network_for_path_size(4095L)
  rejected <- network_for_path_size(4096L)
  expect_length(validate_tracer_network(rejected)$errors$message, 0L)
  results <- local({
    testthat::local_mocked_bindings(
      tempfile = function(...) temporary_root,
      Sys.info = function() c(sysname = "Linux"),
      dir.create = function(...) {
        directory_calls <<- directory_calls + 1L
        stop("Reached directory creation.")
      },
      .package = "base"
    )
    list(
      accepted = tryCatch(tracer_network_to_zip(accepted, archive), error = identity),
      rejected = tryCatch(tracer_network_to_zip(rejected, archive), error = identity)
    )
  })
  expect_match(conditionMessage(results$accepted), "Reached directory creation")
  expect_match(
    conditionMessage(results$rejected),
    "4096 UTF-8 bytes.*path budget of 4095 bytes.*Shorten capsule IDs or reduce nesting"
  )
  expect_identical(directory_calls, 1L)
  expect_false(file.exists(archive))
  expect_false(dir.exists(temporary_root))
})

test_that("whole-network ZIP import enforces configured security limits", {
  archive <- tempfile(fileext = ".zip")
  tracer_network_to_zip(make_zip_test_network(), archive)

  expect_error(tracer_network_from_zip(archive, max_entries = 1L), "entry limit")
  expect_error(tracer_network_from_zip(archive, max_total_uncompressed = 1), "size limits")
  expect_error(tracer_network_from_zip(archive, max_archive_size = 1), "archive size limit")
  expect_error(tracer_network_from_zip(archive, max_table_size = 1), "size limits")
  expect_no_error(tracer_network_from_zip(archive, max_compression_ratio = 1))
  expect_error(tracer_network_from_zip(archive, max_depth = 1L), "nesting limit")
  expect_error(tracer_network_from_zip(archive, max_total_uncompressed = -1), "finite non-negative")
  expect_error(.tracer_zip_path("../data.json", FALSE), "empty, '.' or '..'")
  expect_error(.tracer_zip_path("Top\\\\data.json", FALSE), "absolute or invalid")
})

test_that("ZIP import rejects symlink and unsupported entries before extraction", {
  extraction_calls <- 0L
  testthat::local_mocked_bindings(
    unzip = function(...) {
      extraction_calls <<- extraction_calls + 1L
      stop("Unexpected ZIP extraction.")
    },
    .package = "zip"
  )

  for (type in c("symlink", "FIFO")) {
    archive <- make_zip_entry_fixture(
      c("data.json", "Top/data.json"), c("file", type)
    )
    entries <- zip::zip_list(archive)
    expect_identical(entries$filename, c("data.json", "Top/data.json"))
    expect_identical(entries$type, c("file", type))

    expect_error(tracer_network_from_zip(archive), "symlink or unsupported entry type")
  }
  expect_identical(extraction_calls, 0L)
})

test_that("ZIP import rejects duplicate and case-colliding entries before extraction", {
  extraction_calls <- 0L
  testthat::local_mocked_bindings(
    unzip = function(...) {
      extraction_calls <<- extraction_calls + 1L
      stop("Unexpected ZIP extraction.")
    },
    .package = "zip"
  )
  fixtures <- list(
    list(filenames = c("data.json", "data.json"), types = c("file", "file")),
    list(filenames = c("data.json", "DATA.json"), types = c("file", "file")),
    list(filenames = c("data.json", "Top/", "top/"), types = c("file", "directory", "directory"))
  )
  for (fixture in fixtures) {
    archive <- make_zip_entry_fixture(fixture$filenames, fixture$types)
    entries <- zip::zip_list(archive)
    expect_identical(entries$filename, fixture$filenames)
    expect_identical(entries$type, fixture$types)

    expect_error(tracer_network_from_zip(archive), "duplicate or case-colliding entry paths")
  }
  expect_identical(extraction_calls, 0L)
})

test_that("ZIP import rejects traversal and absolute paths before extraction", {
  extraction_calls <- 0L
  testthat::local_mocked_bindings(
    unzip = function(...) {
      extraction_calls <<- extraction_calls + 1L
      stop("Unexpected ZIP extraction.")
    },
    .package = "zip"
  )
  unsafe_paths <- c("../data.json", "network/../../data.json", "/data.json", "C:/data.json", "Top\\data.json")
  for (path in unsafe_paths) {
    archive <- make_zip_entry_fixture(c("data.json", path))
    entries <- zip::zip_list(archive)
    expect_identical(entries$filename, c("data.json", path))
    expect_identical(entries$type, c("file", "file"))
    message <- if (grepl("..", path, fixed = TRUE)) {
      "empty, '.' or '..'"
    } else {
      "absolute or invalid entry path"
    }

    expect_error(tracer_network_from_zip(archive), message, fixed = TRUE)
  }
  expect_identical(extraction_calls, 0L)
})

test_that("a network can be imported as a nested capsule", {
  destination <- add_tracer_capsule(new_tracer_network(), "Root", "Existing")
  imported <- make_zip_test_network()

  combined <- import_tracer_network_as_capsule(
    destination,
    "Root.Existing",
    "Imported",
    imported
  )

  expect_true(all(c(
    "Root.Existing", "Root.Existing.Imported",
    "Root.Existing.Imported.Top", "Root.Existing.Imported.Top.Nested"
  ) %in% tracer_network_paths(combined)))
  expect_identical(
    get_tracer_table(combined, "Root.Existing.Imported.Top.Nested")$data$Label[1],
    "Unicode café"
  )
  expect_equal(nrow(validate_tracer_network(combined)$errors), 0L)
})

test_that("capsule import preserves valid cross-level references", {
  rows <- function(ids, types, from = "", to = "") {
    data <- new_tracer_table()$data[rep(1L, length(ids)), , drop = FALSE]
    data[] <- ""
    data$ID <- ids
    data$Type <- types
    data$From <- from
    data$To <- to
    data
  }
  destination <- new_tracer_network(rows(
    c("Root.A", "Root.E"), c("node", "edge"),
    from = c("", "Root.A"), to = c("", "Root.Imported.N1")
  ))
  imported <- new_tracer_network(rows("Root.N1", "node"))

  connected <- import_tracer_network_as_capsule(destination, "Root", "Imported", imported)
  expect_identical(connected$data$To[connected$data$ID == "Root.E"], "Root.Imported.N1")
  expect_equal(nrow(validate_tracer_network(connected)$errors), 0L)
  unrelated <- import_tracer_network_as_capsule(destination, "Root", "Other", imported)
  expect_true("Root.Other.N1" %in% unrelated$data$ID)
})
