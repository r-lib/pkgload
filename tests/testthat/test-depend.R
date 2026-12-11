local_load_all_quiet()

test_that("Warn about mismatched version", {
  # Should give a warning about grid version
  expect_snapshot({
    (expect_error(
      load_all("testImportVersion"),
      class = "rlib_error_package_not_found"
    ))
  })
  unload("testImportVersion")
})

test_that("Error on missing dependencies", {
  expect_snapshot({
    (expect_error(
      load_all("testImportMissing"),
      class = "rlib_error_package_not_found"
    ))
  })

  # Loading process will be partially done; unload it
  unload("testImportMissing")
})

test_that("Errors from installed dependencies retain their causes", {
  root <- withr::local_tempdir()
  create_package <- function(name, fields = character(), code = character()) {
    source <- file.path(root, name)
    dir.create(file.path(source, "R"), recursive = TRUE)
    writeLines(
      c(
        paste("Package:", name),
        "Version: 0.0.1",
        "Title: Dependency Fixture",
        "Description: An isolated fixture for testing dependency errors.",
        "Author: A Test",
        "Maintainer: A Test <a@example.org>",
        "License: MIT",
        fields
      ),
      file.path(source, "DESCRIPTION")
    )
    writeLines(character(), file.path(source, "NAMESPACE"))
    writeLines(code, file.path(source, "R", "load.R"))
    source
  }
  lib <- withr::local_tempdir()
  withr::local_libpaths(lib)
  deps <- c("testLoadFailureA", "testLoadFailureB")
  for (dep in deps) {
    source <- create_package(
      dep,
      code = sprintf(
        '.onLoad <- function(...) stop("{%s} fixture failed")',
        dep
      )
    )
    utils::install.packages(
      source,
      lib = lib,
      repos = NULL,
      type = "source",
      INSTALL_opts = "--no-test-load",
      quiet = TRUE
    )
  }

  single <- create_package("testSingleFailure", paste("Imports:", deps[[1]]))
  multiple <- create_package(
    "testMultipleFailures",
    paste("Imports:", paste(deps, collapse = ", "))
  )

  err <- catch_cnd(load_all(single), classes = "error")
  withr::defer(unload("testSingleFailure"))
  expect_s3_class(err$parent, "error")
  expect_match(
    conditionMessage(err),
    "{testLoadFailureA} fixture failed",
    fixed = TRUE
  )

  err <- catch_cnd(load_all(multiple), classes = "error")
  withr::defer(unload("testMultipleFailures"))
  expect_match(
    conditionMessage(err),
    "{testLoadFailureA} fixture failed",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "{testLoadFailureB} fixture failed",
    fixed = TRUE
  )
})

test_that("Packages in depends are required", {
  load_all("testDependMissing")
  expect_true("package:bitops" %in% search())
  unload("testDependMissing")
  detach("package:bitops", unload = TRUE)
})

test_that("Parse dependencies", {
  deps <- parse_deps(
    "\nhttr (< 2.1),\nRCurl (>= 3),\nutils (== 2.12.1),\ntools,\nR (>= 2.10),\nmemoise"
  )
  expect_equal(nrow(deps), 5)
  expect_false("R" %in% deps$name)

  expect_equal(deps$compare, c("<", ">=", "==", NA, NA))
  expect_equal(deps$version, c("2.1", "3", "2.12.1", NA, NA))

  # Invalid version specifications
  expect_snapshot({
    (expect_error(parse_deps("\nhttr (< 2.1),\nRCurl (3.0)")))
    (expect_error(parse_deps("\nhttr (< 2.1),\nRCurl ( 3.0)")))
    (expect_error(parse_deps("\nhttr (< 2.1),\nRCurl (==3.0)")))
    (expect_error(parse_deps("\nhttr (< 2.1),\nRCurl (==3.0 )")))
    (expect_error(parse_deps("\nhttr (< 2.1),\nRCurl ( ==3.0)")))
  })

  # This should be OK (no error)
  deps <- parse_deps("\nhttr (< 2.1),\nRCurl (==  3.0.1)")
  expect_equal(deps$compare, c("<", "=="))
  expect_equal(deps$version, c("2.1", "3.0.1"))
})

test_that("Declared dependencies are added to .Depends object", {
  skip_if_not_installed("httr")
  load_all("testDependsExists")
  expect_equal(
    get(".Depends", "package:testDependsExists", inherits = FALSE),
    "httr"
  )
  unload("testDependsExists")
})
