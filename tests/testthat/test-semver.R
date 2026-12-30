signature <- function(
  params,
  has_default = rep(FALSE, length(params)),
  file = "R/f.R",
  line = 1L
) {
  list(params = params, has_default = has_default, file = file, line = line)
}

api <- function(version, exports, signatures = list()) {
  list(
    package = "pkg",
    version = package_version(version),
    exports = exports,
    signatures = signatures
  )
}

change_texts <- function(changes) vapply(changes, `[[`, "", "text")
change_levels <- function(changes) vapply(changes, `[[`, "", "level")

semver_state <- function(baseline, current, ref = "v1.0.0") {
  list(semver = list(ref = ref, baseline = baseline, current = current))
}

write_semver_pkg <- function(path, version, code, exports) {
  dir.create(file.path(path, "R"), recursive = TRUE, showWarnings = FALSE)
  writeLines(
    c("Package: pkg", paste0("Version: ", version), "License: MIT"),
    file.path(path, "DESCRIPTION")
  )
  writeLines(paste0("export(", exports, ")"), file.path(path, "NAMESPACE"))
  writeLines(code, file.path(path, "R", "f.R"))
}

git_in <- function(path, ...) {
  isolated_config <- c(
    "-c",
    "user.name=gp",
    "-c",
    "user.email=gp@example.com",
    "-c",
    "commit.gpgsign=false",
    "-c",
    "tag.gpgsign=false"
  )
  status <- system2(
    "git",
    shQuote(c("-C", path, isolated_config, ...)),
    stdout = FALSE,
    stderr = FALSE
  )
  if (status != 0L) {
    stop("git ", paste(c(...), collapse = " "), " failed", call. = FALSE)
  }
}

local_tagged_pkg <- function(env = parent.frame()) {
  skip_if_not(has_git(), "git not available")
  path <- file.path(withr::local_tempdir(.local_envir = env), "pkg")
  write_semver_pkg(path, "1.0.0", "f <- function(x, y = 1) x", "f")
  git_in(path, "init", "-q")
  git_in(path, "add", ".")
  git_in(
    path,
    "commit",
    "-q",
    "-m",
    "init"
  )
  git_in(path, "tag", "v1.0.0")
  path
}

describe("semver_bump_level()", {
  it("classifies the first changed component", {
    expect_identical(semver_bump_level("1.2.3", "2.0.0"), "major")
    expect_identical(semver_bump_level("1.2.3", "1.3.0"), "minor")
    expect_identical(semver_bump_level("1.2.3", "1.2.4"), "patch")
  })

  it("returns none for unchanged, dev-only or downgraded versions", {
    v <- package_version
    expect_identical(semver_bump_level(v("1.2.3"), v("1.2.3")), "none")
    expect_identical(semver_bump_level(v("1.2.3"), v("1.2.3.9000")), "none")
    expect_identical(semver_bump_level(v("1.2.3"), v("1.2.2")), "none")
  })

  it("treats missing components as zero", {
    v <- package_version
    expect_identical(semver_bump_level(v("1.2"), v("1.2.1")), "patch")
  })
})

describe("signature_changes()", {
  it("reports nothing for an unchanged signature", {
    sig <- signature(c("x", "y"), c(FALSE, TRUE))
    expect_length(signature_changes("f", sig, sig), 0L)
  })

  it("flags removed arguments as major", {
    changes <- signature_changes("f", signature(c("x", "y")), signature("x"))
    expect_identical(change_levels(changes), "major")
    expect_identical(change_texts(changes), "f(): argument removed: y")
  })

  it("flags reordered positional arguments as major", {
    changes <- signature_changes(
      "f",
      signature(c("x", "y")),
      signature(c("y", "x"))
    )
    expect_identical(
      change_texts(changes),
      "f(): positional arguments changed"
    )
  })

  it("flags an argument inserted before existing ones as major", {
    changes <- signature_changes(
      "f",
      signature(c("x", "y")),
      signature(c("x", "z", "y"), c(FALSE, TRUE, FALSE))
    )
    expect_identical(
      change_texts(changes),
      c("f(): positional arguments changed", "f(): argument added: z")
    )
  })

  it("flags an argument inserted before dots as major", {
    changes <- signature_changes(
      "f",
      signature(c("x", "...")),
      signature(c("x", "na.rm", "..."), c(FALSE, TRUE, FALSE))
    )
    expect_identical(
      change_texts(changes),
      c("f(): positional arguments changed", "f(): argument added: na.rm")
    )
  })

  it("flags an argument moved from after dots to before them as major", {
    changes <- signature_changes(
      "f",
      signature(c("x", "...", "a"), c(FALSE, FALSE, TRUE)),
      signature(c("x", "a", "..."), c(FALSE, TRUE, FALSE))
    )
    expect_identical(change_texts(changes), "f(): positional arguments changed")
  })

  it("allows reordering arguments after dots", {
    changes <- signature_changes(
      "f",
      signature(c("x", "...", "a", "b"), c(FALSE, FALSE, TRUE, TRUE)),
      signature(c("x", "...", "b", "a"), c(FALSE, FALSE, TRUE, TRUE))
    )
    expect_length(changes, 0L)
  })

  it("flags a removed default as major", {
    changes <- signature_changes(
      "f",
      signature(c("x", "y"), c(FALSE, TRUE)),
      signature(c("x", "y"))
    )
    expect_identical(change_texts(changes), "f(): default removed: y")
  })

  it("flags a new argument without default as major", {
    changes <- signature_changes(
      "f",
      signature("x"),
      signature(c("x", "y"))
    )
    expect_identical(change_texts(changes), "f(): required argument added: y")
  })

  it("flags a new argument with a default as minor", {
    changes <- signature_changes(
      "f",
      signature("x"),
      signature(c("x", "y"), c(FALSE, TRUE))
    )
    expect_identical(change_levels(changes), "minor")
    expect_identical(change_texts(changes), "f(): argument added: y")
  })

  it("does not count new dots as an added argument", {
    changes <- signature_changes(
      "f",
      signature("x"),
      signature(c("x", "..."))
    )
    expect_length(changes, 0L)
  })
})

describe("api_changes()", {
  it("flags removed exports as major and added exports as minor", {
    baseline <- api("1.0.0", c("f", "g"))
    current <- api("1.0.0", c("f", "h"), list(h = signature("x", line = 7L)))
    changes <- api_changes(baseline, current)
    expect_identical(
      change_texts(changes),
      c("export removed: g", "export added: h")
    )
    expect_identical(changes[[1]]$file, "NAMESPACE")
    expect_identical(changes[[2]]$line, 7L)
    expect_identical(changes[[2]]$file, "R/f.R")
  })

  it("points added exports without a function definition at NAMESPACE", {
    changes <- api_changes(api("1.0.0", "f"), api("1.0.0", c("f", "dataset")))
    expect_identical(changes[[1]]$file, "NAMESPACE")
    expect_identical(changes[[1]]$line, NA_integer_)
  })

  it("compares signatures of exports present in both versions", {
    baseline <- api("1.0.0", "f", list(f = signature(c("x", "y"))))
    current <- api("1.0.0", "f", list(f = signature("x")))
    expect_identical(
      change_texts(api_changes(baseline, current)),
      "f(): argument removed: y"
    )
  })
})

describe("required_bump_level()", {
  it("requires nothing when the API is unchanged", {
    expect_identical(
      required_bump_level(list(), package_version("1.0.0")),
      "none"
    )
  })

  it("requires the highest level among the changes", {
    changes <- list(list(level = "minor"), list(level = "major"))
    expect_identical(
      required_bump_level(changes, package_version("1.0.0")),
      "major"
    )
  })

  it("allows breaking changes in a minor bump before 1.0.0", {
    changes <- list(list(level = "major"))
    expect_identical(
      required_bump_level(changes, package_version("0.3.0")),
      "minor"
    )
  })
})

describe("semver_bump check", {
  breaking_baseline <- api("1.0.0", c("f", "g"))

  it("returns NA when the prep found no tag", {
    result <- CHECKS$semver_bump$check(list(semver = NA))
    expect_true(is.na(result$status))
  })

  it("returns NA when the prep failed", {
    state <- list(semver = try(stop("fail"), silent = TRUE))
    expect_true(is.na(CHECKS$semver_bump$check(state)$status))
  })

  it("passes when the bump covers the API change", {
    state <- semver_state(breaking_baseline, api("2.0.0", "f"))
    expect_true(CHECKS$semver_bump$check(state)$status)
  })

  it("fails with positions when a breaking change gets a minor bump", {
    state <- semver_state(breaking_baseline, api("1.1.0", "f"))
    result <- CHECKS$semver_bump$check(state)
    expect_false(result$status)
    expect_identical(result$required, "major")
    expect_identical(result$positions[[1]]$line, "export removed: g")
  })

  it("only reports the breaking changes when the bump must be major", {
    current <- api("1.0.1", c("f", "h"), list(h = signature("x")))
    result <- CHECKS$semver_bump$check(semver_state(breaking_baseline, current))
    lines <- vapply(result$positions, `[[`, "", "line")
    expect_identical(lines, "export removed: g")
  })

  it("reports added exports when only a minor bump is missing", {
    current <- api("1.0.1", c("f", "h"), list(h = signature("x")))
    result <- CHECKS$semver_bump$check(semver_state(api("1.0.0", "f"), current))
    expect_false(result$status)
    expect_identical(result$required, "minor")
    lines <- vapply(result$positions, `[[`, "", "line")
    expect_identical(lines, "export added: h")
  })

  it("does not evaluate code in the tag or change texts when printed", {
    current <- api("1.1.0", "f")
    baseline <- api("1.0.0", c("f", "{stop('g')}"))
    state <- semver_state(baseline, current, ref = "v{stop('tag')}")
    state$checks$semver_bump <- CHECKS$semver_bump$check(state)
    advice <- cli::format_inline(CHECKS$semver_bump$gp(state))
    expect_match(advice, "v{stop('tag')}", fixed = TRUE)
    expect_match(advice, "export removed: {stop('g')}", fixed = TRUE)
  })

  it("prints tags with unbalanced braces literally", {
    for (tag in c("v1{", "v1}")) {
      state <- semver_state(api("1.0.0", c("f", "g")), api("1.1.0", "f"), tag)
      state$checks$semver_bump <- CHECKS$semver_bump$check(state)
      advice <- cli::format_inline(CHECKS$semver_bump$gp(state))
      expect_match(
        cli::ansi_strip(advice),
        paste0('"', tag, '" (1.0.0)'),
        fixed = TRUE
      )
    }
  })

  it("reports info instead of failing for dev versions", {
    state <- semver_state(breaking_baseline, api("1.0.0.9000", "f"))
    result <- CHECKS$semver_bump$check(state)
    expect_true(result$status)
    expect_identical(result$type, "info")
    expect_identical(result$required, "major")
  })

  it("names the required bump and baseline in its advice", {
    state <- semver_state(breaking_baseline, api("1.1.0", "f"))
    state$checks$semver_bump <- CHECKS$semver_bump$check(state)
    advice <- CHECKS$semver_bump$gp(state)
    expect_match(advice, "major", fixed = TRUE)
    expect_match(advice, "v1.0.0", fixed = TRUE)
    expect_match(advice, "export removed: g", fixed = TRUE)
  })
})

describe("semver prep", {
  it("returns NA outside a git repository", {
    skip_if_not(has_git(), "git not available")
    path <- file.path(withr::local_tempdir(), "pkg")
    write_semver_pkg(path, "1.0.0", "f <- function(x) x", "f")
    withr::local_envvar(GIT_CEILING_DIRECTORIES = dirname(path))
    expect_null(semver_baseline_ref(path))
    expect_identical(semver_snapshots(path), NA)
  })

  it("returns NA when git is not installed", {
    path <- local_tagged_pkg()
    expect_type(semver_snapshots(path), "list")
    local_mocked_bindings(has_git = function() FALSE)
    expect_identical(semver_snapshots(path), NA)
  })

  it("returns NA when the tag predates the package files", {
    path <- local_tagged_pkg()
    git_in(path, "rm", "-q", "--cached", "NAMESPACE")
    git_in(
      path,
      "commit",
      "-q",
      "-m",
      "drop namespace"
    )
    git_in(path, "tag", "v1.0.1")
    expect_identical(semver_baseline_ref(path), "v1.0.1")
    expect_identical(semver_snapshots(path), NA)
  })

  it("ignores tags that git would read as an option", {
    local_mocked_bindings(
      has_git = function() TRUE,
      git_lines = function(path, args) "--output=x"
    )
    expect_null(semver_baseline_ref("."))
  })

  it("does not pass the tag name through the shell unquoted", {
    skip_on_os("windows")
    path <- local_tagged_pkg()
    withr::local_dir(dirname(path))
    marker <- file.path(dirname(path), "injected")
    git_in(path, "commit", "-q", "--allow-empty", "-m", "next")
    git_in(path, "tag", "v2;touch${IFS}injected;#")
    expect_identical(semver_baseline_ref(path), "v2;touch${IFS}injected;#")
    snapshots <- semver_snapshots(path)
    expect_false(file.exists(marker))
    expect_identical(snapshots$baseline$signatures$f$params, c("x", "y"))
  })

  it("returns NA when the package was renamed since the tag", {
    path <- local_tagged_pkg()
    expect_type(semver_snapshots(path), "list")
    desc_path <- file.path(path, "DESCRIPTION")
    writeLines(
      sub("^Package: pkg$", "Package: renamed", readLines(desc_path)),
      desc_path
    )
    expect_identical(semver_snapshots(path), NA)
  })

  it("snapshots the exported API at the latest tag and now", {
    path <- local_tagged_pkg()
    write_semver_pkg(path, "1.1.0", "f <- function(x) x", "f")
    snapshots <- semver_snapshots(path)
    expect_identical(snapshots$ref, "v1.0.0")
    expect_identical(snapshots$baseline$signatures$f$params, c("x", "y"))
    expect_identical(
      snapshots$baseline$signatures$f$has_default,
      c(FALSE, TRUE)
    )
    expect_identical(snapshots$current$signatures$f$params, "x")
    expect_identical(format(snapshots$current$version), "1.1.0")
  })

  it("treats registered S3 methods as exports", {
    path <- file.path(withr::local_tempdir(), "pkg")
    write_semver_pkg(
      path,
      "1.0.0",
      "print.thing <- function(x, ...) x",
      "f"
    )
    writeLines("S3method(print, thing)", file.path(path, "NAMESPACE"))
    snapshot <- package_api(path)
    expect_identical(snapshot$exports, "print.thing")
    expect_identical(snapshot$signatures$print.thing$params, c("x", "..."))
  })

  it("uses the last definition when a function is defined twice", {
    path <- file.path(withr::local_tempdir(), "pkg")
    write_semver_pkg(
      path,
      "1.0.0",
      c("f <- function(x) x", "f <- function(x, y) x"),
      "f"
    )
    expect_identical(package_api(path)$signatures$f$params, c("x", "y"))
  })

  it("includes functions matched by exportPattern", {
    path <- file.path(withr::local_tempdir(), "pkg")
    write_semver_pkg(path, "1.0.0", "f <- function(x) x", "f")
    writeLines('exportPattern("^[a-z]")', file.path(path, "NAMESPACE"))
    expect_identical(package_api(path)$exports, "f")
  })

  it("reads sources in the encoding declared in DESCRIPTION", {
    path <- file.path(withr::local_tempdir(), "pkg")
    write_semver_pkg(path, "1.0.0", "", c("f", "g"))
    cat(
      "Encoding: latin1\n",
      file = file.path(path, "DESCRIPTION"),
      append = TRUE
    )
    con <- file(file.path(path, "R", "f.R"), "wb")
    writeBin(
      charToRaw("f <- function(x) 'caf\xe9'\ng <- function(y) y\n"),
      con
    )
    close(con)
    expect_named(package_api(path)$signatures, c("f", "g"))
  })

  it("leaves excluded files out of the API", {
    path <- file.path(withr::local_tempdir(), "pkg")
    write_semver_pkg(path, "1.0.0", "f <- function(x) x", "f")
    expect_named(package_api(path)$signatures, "f")
    expect_length(package_api(path, exclude_path = "R/f.R")$signatures, 0L)
  })

  it("only copies R source files from the tag", {
    path <- local_tagged_pkg()
    writeLines("not R code (", file.path(path, "R", "notes.txt"))
    git_in(path, "add", ".")
    git_in(path, "commit", "-q", "-m", "notes")
    git_in(path, "tag", "v1.0.1")
    expect_identical(semver_baseline_ref(path), "v1.0.1")
    expect_named(semver_snapshots(path)$baseline$signatures, "f")
  })

  it("compares against a configured git reference instead of the tag", {
    path <- local_tagged_pkg()
    write_semver_pkg(path, "2.0.0", "f <- function(x) x", "f")
    git_in(path, "commit", "-q", "-am", "release 2.0.0")
    write_semver_pkg(
      path,
      "2.0.0",
      c("f <- function(x) x", "g <- function(x) x"),
      c("f", "g")
    )

    expect_identical(semver_snapshots(path)$ref, "v1.0.0")
    snapshots <- semver_snapshots(path, ref = "HEAD")
    expect_identical(snapshots$ref, "HEAD")
    expect_identical(snapshots$baseline$exports, "f")
    expect_identical(format(snapshots$baseline$version), "2.0.0")
  })

  it("warns and returns NA for a git reference that does not exist", {
    path <- local_tagged_pkg()
    expect_warning(
      expect_identical(semver_snapshots(path, ref = "no-such-ref"), NA),
      "Can't find git reference"
    )
  })

  it("uses the semver_ref option through gp()", {
    path <- local_tagged_pkg()
    write_semver_pkg(path, "2.0.0", "f <- function(x) x", "f")
    git_in(path, "commit", "-q", "-am", "release 2.0.0")
    write_semver_pkg(
      path,
      "2.0.0",
      c("f <- function(x) x", "g <- function(x) x"),
      c("f", "g")
    )
    passed <- function() {
      res <- results(gp(path, checks = "semver_bump"))
      res$passed[res$check == "semver_bump"]
    }
    expect_true(passed())
    withr::local_options(goodpractice.semver_ref = "HEAD")
    expect_false(passed())
  })

  it("flags a breaking change with too small a bump through gp()", {
    path <- local_tagged_pkg()
    write_semver_pkg(path, "1.1.0", "f <- function(x) x", "f")
    res <- results(gp(path, checks = "semver_bump"))
    expect_false(res$passed[res$check == "semver_bump"])
  })
})

describe("semver_ref()", {
  it("is NULL when neither option nor environment variable is set", {
    withr::local_options(goodpractice.semver_ref = NULL)
    withr::local_envvar(GP_SEMVER_REF = "")
    expect_null(semver_ref())
  })

  it("reads the environment variable", {
    withr::local_options(goodpractice.semver_ref = NULL)
    withr::local_envvar(GP_SEMVER_REF = "origin/main")
    expect_identical(semver_ref(), "origin/main")
  })

  it("prefers the option over the environment variable", {
    withr::local_options(goodpractice.semver_ref = "HEAD")
    withr::local_envvar(GP_SEMVER_REF = "origin/main")
    expect_identical(semver_ref(), "HEAD")
  })
})
