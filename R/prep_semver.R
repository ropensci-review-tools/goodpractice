#' @include lists.R prep_utils.R treesitter.R

PREPS$semver <- function(state, path = state$path, quiet) {
  exclude_path <- state$exclude_path %||% character()
  run_prep_step(
    state,
    "semver",
    function(path) {
      semver_snapshots(normalizePath(path), exclude_path)
    },
    path = path,
    silent = quiet
  )
}

#' @noRd
git_lines <- function(path, args) {
  out <- suppressWarnings(
    system2(
      "git",
      shQuote(c("-C", path, "-c", "core.quotePath=false", args)),
      stdout = TRUE,
      stderr = FALSE
    )
  )
  if (!is.null(attr(out, "status"))) {
    return(NULL)
  }
  out
}

#' @noRd
has_git <- function() {
  nzchar(Sys.which("git"))
}

#' @noRd
latest_git_tag <- function(path) {
  if (!has_git()) {
    return(NULL)
  }
  tag <- git_lines(path, c("describe", "--tags", "--abbrev=0"))
  if (length(tag) == 1L && startsWith(tag, "-")) NULL else tag
}

#' @noRd
checkout_tag_sources <- function(path, tag, dest) {
  r_files <- git_lines(path, c("ls-tree", "--name-only", tag, "--", "R/"))
  r_files <- grep(default_r_file_pattern(), r_files, value = TRUE)
  files <- c("DESCRIPTION", "NAMESPACE", r_files)
  dir.create(file.path(dest, "R"), recursive = TRUE, showWarnings = FALSE)
  for (file in files) {
    content <- git_lines(path, c("show", paste0(tag, ":./", file)))
    if (is.null(content)) {
      return(FALSE)
    }
    writeLines(content, file.path(dest, file))
  }
  TRUE
}

#' @noRd
semver_snapshots <- function(path, exclude_path = character()) {
  tag <- latest_git_tag(path)
  if (is.null(tag)) {
    return(NA)
  }

  baseline_dir <- file.path(tempfile("semver"), basename(path))
  on.exit(unlink(dirname(baseline_dir), recursive = TRUE), add = TRUE)
  if (!checkout_tag_sources(path, tag, baseline_dir)) {
    return(NA)
  }

  baseline <- package_api(baseline_dir, exclude_path)
  current <- package_api(path, exclude_path)
  if (!identical(baseline$package, current$package)) {
    return(NA)
  }

  list(tag = tag, baseline = baseline, current = current)
}

#' @noRd
package_api <- function(path, exclude_path = character()) {
  desc <- desc::description$new(file.path(path, "DESCRIPTION"))
  ns <- parseNamespaceFile(basename(path), dirname(path))

  encoding <- desc$get_field("Encoding", default = "UTF-8")
  functions <- ts_parse(path, exclude_path, encoding = encoding)$functions
  fn_names <- vapply(functions, `[[`, "", "name")

  exports <- c(ns$exports, ns_s3_method_names(ns))
  for (pattern in ns$exportPatterns) {
    exports <- c(exports, grep(pattern, fn_names, value = TRUE))
  }
  exports <- unique(exports)

  is_last_definition <- !duplicated(fn_names, fromLast = TRUE)
  exported_fns <- functions[fn_names %in% exports & is_last_definition]
  signatures <- lapply(exported_fns, function(fn) {
    params <- function_parameters(fn$fn_node)
    list(
      params = params$name,
      has_default = params$has_default,
      file = file.path("R", basename(fn$file)),
      line = fn$line
    )
  })
  names(signatures) <- vapply(exported_fns, `[[`, "", "name")

  list(
    package = desc$get_field("Package"),
    version = desc$get_version(),
    exports = exports,
    signatures = signatures
  )
}

#' @noRd
function_parameters <- function(fn_node) {
  params_node <- treesitter::node_child_by_field_name(fn_node, "parameters")
  params <- Filter(
    function(node) treesitter::node_type(node) == "parameter",
    treesitter::node_children(params_node)
  )
  list(
    name = vapply(
      params,
      function(node) {
        treesitter::node_text(treesitter::node_child_by_field_name(
          node,
          "name"
        ))
      },
      ""
    ),
    has_default = vapply(
      params,
      function(node) {
        !is.null(treesitter::node_child_by_field_name(node, "default"))
      },
      logical(1)
    )
  )
}
