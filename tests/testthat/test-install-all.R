test_that("installer inventory helpers return stable package vectors", {
  packages <- .getPackageList()
  github <- .getPackageGitHubList()
  gitlab <- .getPackageGitLabList()

  expect_type(packages, "character")
  expect_false(anyNA(packages))
  expect_false(any(packages == ""))
  expect_type(github, "character")
  expect_type(gitlab, "character")

  expect_true(.is.installed("methods"))
  expect_false(
    .is.installed(
      "a_package_that_does_not_exist_123"
    )
  )

  expect_identical(
    unname(
      .loadLib(
        list("methods", c("stats", "methods"))
      )
    ),
    c(TRUE, TRUE)
  )
})


test_that("installer defaults retain the installed inventory and dispatch signature", {
  expect_identical(
    .get_module_packages(),
    .get_module_packages(
      dir = system.file("reportSections", package = "camtrapReport")
    )
  )
  expect_identical(
    methods::getGeneric("install_all")@signature,
    c("pkgs", "update", "github", "gitlab")
  )
})


test_that("install_all discovers custom dependencies without changing modules", {
  module_dir <- withr::local_tempdir()
  writeLines(
    c("ID,name,parent,formats", "1,leuven_activity_overlap,.root,both"),
    file.path(module_dir, "__modulesList.csv")
  )
  writeLines(
    c(
      "---",
      "name: leuven_activity_overlap",
      "title: Custom activity overlap",
      "parent: null",
      "code: |",
      "  #| packages: ct, lubridate, ct",
      "  stop('Module code must not run during dependency discovery')",
      "---"
    ),
    file.path(module_dir, "leuven_activity_overlap.yml")
  )
  writeLines(
    c(
      "---",
      "name: custom_yaml_module",
      "title: Custom YAML module",
      "parent: null",
      "code: |",
      "  #| packages: customYamlPackage, lubridate",
      "  stop('Module code must not run during dependency discovery')",
      "---"
    ),
    file.path(module_dir, "custom.yaml")
  )
  files <- list.files(module_dir, full.names = TRUE, recursive = TRUE, all.files = TRUE)
  hashes <- tools::md5sum(files)
  calls <- new.env(parent = emptyenv())
  default_packages <- c("bundledPackage", "lubridate")

  local_mocked_bindings(
    .getPackageList = function() default_packages,
    .getPackageGitHubList = function() character(),
    .is.installed = function(n) {
      calls$checked <- n
      stats::setNames(n %in% default_packages, n)
    },
    .installPak = function(references, ...) {
      calls$references <- references
      calls$dots <- list(...)
      invisible(NULL)
    },
    .detachPackage = function(n, ...) {
      calls$detached <- n
      invisible(NULL)
    },
    .package = "camtrapReport"
  )
  withr::local_dir(module_dir)

  expect_message(install_all(), "All required packages have already been installed")
  expect_identical(calls$checked, default_packages)
  expect_message(install_all(dir = NULL), "All required packages have already been installed")
  expect_identical(calls$checked, default_packages)
  expect_null(calls$references)

  expect_null(
    install_all(c("ct", "manualPackage"), FALSE, TRUE, FALSE, ask = TRUE, dir = module_dir)
  )
  expect_identical(
    calls$checked,
    c(default_packages, "ct", "customYamlPackage", "manualPackage")
  )
  expect_identical(unname(calls$references), c("ct", "customYamlPackage", "manualPackage"))
  expect_identical(calls$dots, list(ask = TRUE))

  expect_warning(install_All(dir = module_dir), "deprecated", fixed = TRUE)
  expect_identical(unname(calls$references), c("ct", "customYamlPackage"))

  expect_null(install_all(dir = module_dir, update = TRUE))
  expect_identical(calls$detached, c(default_packages, "ct", "customYamlPackage"))
  expect_identical(
    unname(calls$references),
    paste0(c(default_packages, "ct", "customYamlPackage"), "?reinstall")
  )
  expect_identical(
    list.files(module_dir, full.names = TRUE, recursive = TRUE, all.files = TRUE),
    files
  )
  expect_identical(tools::md5sum(files), hashes)
})


test_that("install_all rejects invalid custom directories without installing", {
  local_mocked_bindings(
    .getPackageList = function() character(),
    .installPak = function(...) fail("invalid directories must not trigger installation"),
    .package = "camtrapReport"
  )
  module_dir <- withr::local_tempdir()
  module_file <- file.path(module_dir, "custom.yml")
  writeLines("name: custom", module_file)

  for (dir in list(NA_character_, character(), c(module_dir, module_dir),
                   1, "", file.path(module_dir, "missing"), module_file)) {
    expect_error(
      install_all(dir = dir),
      "'dir' must be NULL or a path to an existing module directory.",
      fixed = TRUE
    )
  }
  expect_error(install_all(dir = module_dir), "__modulesList.csv", fixed = TRUE)
})


test_that("pak remote references retain package names and sources", {
  github <- .pakRemoteReferences(
    c(examplePackage = "owner/repository"),
    source = "github"
  )

  gitlab <- .pakRemoteReferences(
    c(otherPackage = "group/project"),
    source = "gitlab"
  )

  expect_identical(
    github,
    c(examplePackage = "examplePackage=github::owner/repository")
  )

  expect_identical(
    gitlab,
    c(otherPackage = "otherPackage=gitlab::group/project")
  )

  expect_identical(
    .pakRemoteReferences(character(), "github"),
    stats::setNames(character(), character())
  )
})


test_that("pak remote references reject incomplete configuration", {
  expect_error(
    .pakRemoteReferences(
      "owner/repository",
      source = "github"
    ),
    "named character vector",
    fixed = TRUE
  )

  expect_error(
    .pakRemoteReferences(
      c(examplePackage = ""),
      source = "github"
    ),
    "must not be empty",
    fixed = TRUE
  )

  expect_error(
    .pakRemoteReferences(
      c(examplePackage = "owner/repository"),
      source = "invalid"
    ),
    "'arg' should be one of",
    fixed = TRUE
  )
})


test_that("pak reinstall references preserve existing query parameters", {
  references <- c(
    cranPackage = "cranPackage",
    githubPackage = "githubPackage=github::owner/repository?subdir=pkg"
  )

  expect_identical(
    .pakReinstallReferences(references),
    c(
      cranPackage = "cranPackage?reinstall",
      githubPackage = paste0(
        "githubPackage=github::owner/repository?subdir=pkg",
        "&reinstall"
      )
    )
  )

  expect_identical(
    .pakReinstallReferences(character()),
    character()
  )
})


test_that("pak installation helper handles empty input without pak", {
  expect_null(.installPak(character()))
})


test_that("pak installation helper gives a clear missing-package error", {
  local_mocked_bindings(
    requireNamespace = function(...) FALSE,
    .package = "base"
  )

  expect_error(
    .installPak("examplePackage"),
    "Package 'pak' is required",
    fixed = TRUE
  )
})


test_that("install_all rejects invalid primary arguments", {
  expect_error(
    install_all(update = NA),
    "'update' must be TRUE or FALSE",
    fixed = TRUE
  )

  expect_error(
    install_all(update = 1),
    "'update' must be TRUE or FALSE",
    fixed = TRUE
  )

  expect_error(
    install_all(update = c(TRUE, FALSE)),
    "'update' must be TRUE or FALSE",
    fixed = TRUE
  )

  expect_error(
    install_all(pkgs = 1),
    "'pkgs' must be NULL or a character vector",
    fixed = TRUE
  )

  expect_error(
    install_all(pkgs = c("methods", NA_character_)),
    "'pkgs' must be NULL or a character vector",
    fixed = TRUE
  )
})


test_that("install_all reports an empty optional inventory", {
  local_mocked_bindings(
    .getPackageList = function() character(),
    .getPackageGitHubList = function() character(),
    .package = "camtrapReport"
  )

  expect_message(
    result <- install_all(gitlab = FALSE),
    "No optional packages are configured for installation",
    fixed = TRUE
  )

  expect_null(result)
})


test_that("install_all does nothing when requested packages are installed", {
  capture <- new.env(parent = emptyenv())
  capture$checked_packages <- character()

  local_mocked_bindings(
    .getPackageList = function() c("methods", "stats"),
    .getPackageGitHubList = function() character(),
    .is.installed = function(n) {
      capture$checked_packages <- as.character(n)
      stats::setNames(rep(TRUE, length(n)), n)
    },
    .installPak = function(...) {
      fail("pak should not be called for an installed inventory")
    },
    .package = "camtrapReport"
  )

  expect_message(
    result <- install_all(
      pkgs = c(" methods ", "", "stats"),
      update = FALSE,
      gitlab = FALSE
    ),
    "All required packages have already been installed",
    fixed = TRUE
  )

  expect_null(result)
  expect_setequal(capture$checked_packages, c("methods", "stats"))
})


test_that("install_all sends only missing CRAN packages to pak", {
  calls <- new.env(parent = emptyenv())

  local_mocked_bindings(
    .getPackageList = function() c("methods", "missingPackage"),
    .getPackageGitHubList = function() character(),
    .is.installed = function(n) {
      stats::setNames(n == "methods", n)
    },
    .installPak = function(references, ...) {
      calls$references <- references
      calls$dots <- list(...)
      invisible(NULL)
    },
    .package = "camtrapReport"
  )

  expect_null(
    install_all(
      update = FALSE,
      gitlab = FALSE,
      upgrade = TRUE
    )
  )

  expect_identical(unname(calls$references), "missingPackage")
  expect_identical(calls$dots, list(upgrade = TRUE))
})


test_that("install_all sends named GitHub and GitLab references to pak", {
  calls <- new.env(parent = emptyenv())

  local_mocked_bindings(
    .getPackageList = function() {
      c("cranPackage", "githubPackage", "gitlabPackage")
    },
    .getPackageGitHubList = function() {
      c(githubPackage = "owner/repository")
    },
    .getPackageGitLabList = function() {
      c(gitlabPackage = "group/project")
    },
    .is.installed = function(n) {
      stats::setNames(rep(FALSE, length(n)), n)
    },
    .installPak = function(references, ...) {
      calls$references <- references
      invisible(NULL)
    },
    .package = "camtrapReport"
  )

  expect_null(
    install_all(
      update = FALSE,
      github = TRUE,
      gitlab = TRUE
    )
  )

  expect_identical(
    calls$references,
    c(
      "cranPackage",
      githubPackage = "githubPackage=github::owner/repository",
      gitlabPackage = "gitlabPackage=gitlab::group/project"
    )
  )
})


test_that("remote package configuration takes precedence over CRAN", {
  capture <- new.env(parent = emptyenv())
  capture$references <- NULL

  local_mocked_bindings(
    .getPackageList = function() c("sharedPackage", "cranPackage"),
    .getPackageGitHubList = function() {
      c(sharedPackage = "owner/repository")
    },
    .is.installed = function(n) {
      stats::setNames(rep(FALSE, length(n)), n)
    },
    .installPak = function(x, ...) {
      capture$references <- x
      invisible(NULL)
    },
    .package = "camtrapReport"
  )

  expect_null(install_all(update = FALSE, gitlab = FALSE))

  expect_identical(
    capture$references,
    c(
      "cranPackage",
      sharedPackage = "sharedPackage=github::owner/repository"
    )
  )
})


test_that("install_all rejects packages configured for two remotes", {
  local_mocked_bindings(
    .getPackageList = function() character(),
    .getPackageGitHubList = function() {
      c(sharedPackage = "owner/repository")
    },
    .getPackageGitLabList = function() {
      c(sharedPackage = "group/project")
    },
    .package = "camtrapReport"
  )

  expect_error(
    install_all(github = TRUE, gitlab = TRUE),
    "configured for both GitHub and GitLab",
    fixed = TRUE
  )
})


test_that("install_all omits disabled remote inventories", {
  capture <- new.env(parent = emptyenv())
  capture$installed_references <- NULL

  local_mocked_bindings(
    .getPackageList = function() "cranPackage",
    .getPackageGitHubList = function() {
      fail("disabled GitHub inventory should not be read")
    },
    .getPackageGitLabList = function() {
      fail("disabled GitLab inventory should not be read")
    },
    .is.installed = function(n) {
      stats::setNames(rep(FALSE, length(n)), n)
    },
    .installPak = function(references, ...) {
      capture$installed_references <- references
      invisible(NULL)
    },
    .package = "camtrapReport"
  )

  expect_null(
    install_all(
      github = FALSE,
      gitlab = FALSE
    )
  )

  expect_identical(capture$installed_references, "cranPackage")
})


test_that("install_all update mode sends reinstall references to pak", {
  calls <- new.env(parent = emptyenv())

  local_mocked_bindings(
    .getPackageList = function() "optionalPackage",
    .getPackageGitHubList = function() {
      c(remotePackage = "owner/repository")
    },
    .detachPackage = function(n, ...) {
      calls$detached <- n
      invisible(NULL)
    },
    .installPak = function(references, ...) {
      calls$references <- references
      calls$dots <- list(...)
      invisible(NULL)
    },
    .package = "camtrapReport"
  )

  expect_null(
    install_all(
      update = TRUE,
      gitlab = FALSE,
      dependencies = TRUE
    )
  )

  expect_setequal(
    calls$detached,
    c("optionalPackage", "remotePackage")
  )

  expect_identical(
    calls$references,
    c(
      "optionalPackage?reinstall",
      remotePackage = paste0(
        "remotePackage=github::owner/repository",
        "?reinstall"
      )
    )
  )

  expect_identical(calls$dots, list(dependencies = TRUE))
})


test_that("install_all update mode protects base and recommended packages", {
  local_mocked_bindings(
    .getPackageList = function() c("methods", "stats"),
    .getPackageGitHubList = function() character(),
    .detachPackage = function(...) {
      fail("protected packages should not be detached")
    },
    .installPak = function(...) {
      fail("protected packages should not be reinstalled")
    },
    .package = "camtrapReport"
  )

  expect_message(
    result <- install_all(
      update = TRUE,
      gitlab = FALSE
    ),
    "There are no optional packages to update",
    fixed = TRUE
  )

  expect_null(result)
})


test_that("install_All remains available as a deprecated alias", {
  local_mocked_bindings(
    .getPackageList = function() character(),
    .getPackageGitHubList = function() character(),
    .package = "camtrapReport"
  )
  
  expect_warning(
    install_All(
      github = FALSE,
      gitlab = FALSE
    ),
    "deprecated",
    fixed = TRUE
  )
  
  expect_null(
    suppressWarnings(
      install_All(
        github = FALSE,
        gitlab = FALSE
      )
    )
  )
})
