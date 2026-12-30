#' @include lists.R

SEMVER_LEVELS <- c("none", "patch", "minor", "major")

#' @noRd
semver_bump_level <- function(old, new) {
  old <- unlist(package_version(old))[1:3]
  new <- unlist(package_version(new))[1:3]
  old[is.na(old)] <- 0L
  new[is.na(new)] <- 0L
  changed <- which(old != new)
  if (length(changed) == 0L || new[changed[1]] < old[changed[1]]) {
    return("none")
  }
  SEMVER_LEVELS[5L - changed[1]]
}

#' @noRd
signature_changes <- function(name, old, new) {
  change <- function(level, text) {
    list(
      level = level,
      file = new$file,
      line = new$line,
      text = paste0(name, "(): ", text)
    )
  }
  changes <- list()

  removed <- setdiff(old$params, new$params)
  if (length(removed) > 0L) {
    changes <- c(
      changes,
      list(change(
        "major",
        paste0("argument removed: ", toString(removed))
      ))
    )
  }

  dots_at <- match("...", old$params, nomatch = length(old$params) + 1L)
  positional <- old$params[seq_len(dots_at - 1L)]
  new_positional <- if ("..." %in% old$params) {
    new$params[seq_len(match("...", new$params, nomatch = 1L) - 1L)]
  } else {
    new$params[seq_along(positional)]
  }
  if (length(removed) == 0L && !identical(new_positional, positional)) {
    changes <- c(
      changes,
      list(change("major", "positional arguments changed"))
    )
  }

  kept <- intersect(old$params, new$params)
  lost_default <- kept[
    old$has_default[match(kept, old$params)] &
      !new$has_default[match(kept, new$params)]
  ]
  if (length(lost_default) > 0L) {
    changes <- c(
      changes,
      list(change(
        "major",
        paste0("default removed: ", toString(lost_default))
      ))
    )
  }

  added <- setdiff(new$params, c(old$params, "..."))
  required <- added[!new$has_default[match(added, new$params)]]
  if (length(required) > 0L) {
    changes <- c(
      changes,
      list(change(
        "major",
        paste0("required argument added: ", toString(required))
      ))
    )
  }
  if (length(setdiff(added, required)) > 0L) {
    changes <- c(
      changes,
      list(change(
        "minor",
        paste0("argument added: ", toString(setdiff(added, required)))
      ))
    )
  }
  changes
}

#' @noRd
api_changes <- function(baseline, current) {
  removed <- lapply(setdiff(baseline$exports, current$exports), function(x) {
    list(
      level = "major",
      file = "NAMESPACE",
      line = NA_integer_,
      text = paste0("export removed: ", x)
    )
  })
  added <- lapply(setdiff(current$exports, baseline$exports), function(x) {
    sig <- current$signatures[[x]]
    list(
      level = "minor",
      file = sig$file %||% "NAMESPACE",
      line = sig$line %||% NA_integer_,
      text = paste0("export added: ", x)
    )
  })
  common <- intersect(names(baseline$signatures), names(current$signatures))
  modified <- unlist(
    lapply(common, function(x) {
      signature_changes(x, baseline$signatures[[x]], current$signatures[[x]])
    }),
    recursive = FALSE
  )
  c(removed, added, modified)
}

#' @noRd
required_bump_level <- function(changes, baseline_version) {
  change_levels <- vapply(changes, `[[`, "", "level")
  required <- SEMVER_LEVELS[max(match(c("none", change_levels), SEMVER_LEVELS))]
  if (required == "major" && unlist(baseline_version)[1] == 0L) {
    "minor"
  } else {
    required
  }
}

CHECKS$semver_bump <- make_check(
  description = "Version bump matches API changes since the last git tag",
  tags = c("warning", "DESCRIPTION"),
  preps = "semver",

  gp = function(state) {
    res <- state$checks$semver_bump
    escape_braces <- function(x) gsub("([{}])", "\\1\\1", x)
    changes <- vapply(res$positions, `[[`, "", "line")
    paste0(
      "make the next release at least a {.strong ",
      res$required,
      "} version bump over ",
      escape_braces(cli::format_inline("{.val {res$tag}}")),
      " (",
      res$baseline_version,
      "), because the exported API changed: ",
      escape_braces(paste(changes, collapse = "; ")),
      ". Semantic versioning ({.url https://semver.org}) tells users
      which updates can break their code. Version is currently ",
      res$current_version,
      "."
    )
  },

  check = function(state) {
    if (
      identical(state$semver, NA) ||
        inherits(state$semver, "try-error")
    ) {
      return(na_result())
    }

    baseline <- state$semver$baseline
    current <- state$semver$current
    changes <- api_changes(baseline, current)
    required <- required_bump_level(changes, baseline$version)
    actual <- semver_bump_level(baseline$version, current$version)

    if (match(actual, SEMVER_LEVELS) >= match(required, SEMVER_LEVELS)) {
      return(check_result(TRUE))
    }

    driving <- Filter(function(x) x$level == "major", changes)
    if (length(driving) == 0L) {
      driving <- changes
    }
    positions <- lapply(driving, function(x) {
      check_position(x$file, x$line, line = x$text)
    })
    is_dev_version <- length(unlist(current$version)) > 3L

    check_result(
      is_dev_version,
      positions,
      type = if (is_dev_version) "info" else "error",
      required = required,
      tag = state$semver$tag,
      baseline_version = format(baseline$version),
      current_version = format(current$version)
    )
  }
)
