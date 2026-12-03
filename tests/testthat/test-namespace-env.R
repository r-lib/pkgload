test_that("respects version separator", {
  ns <- create_ns_env(test_path("testVersionSep"))
  defer(unregister_namespace("testVersionSep"))

  expect_equal(getNamespaceInfo(ns, "spec")[["version"]], "0.0.0-9000")
})

test_that("explicit exports inherited from base are available", {
  local_load_all_quiet()
  path <- withr::local_tempdir()
  writeLines(
    c("Package: testBaseExports", "Version: 0.1"),
    file.path(path, "DESCRIPTION")
  )
  writeLines("export(print)", file.path(path, "NAMESPACE"))

  expect_no_warning(load_all(path, export_all = FALSE, attach = FALSE))
  defer(unload("testBaseExports"))

  expect_identical(testBaseExports::print, base::print)
})
