test_that("unregister finds S3 generics past non-function bindings", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "R"))
  writeLines(
    c("Package: testS3shadow", "Version: 1.0"),
    file.path(path, "DESCRIPTION")
  )
  writeLines(
    "S3method(logLik,pkgload_shadow_generic)",
    file.path(path, "NAMESPACE")
  )
  writeLines(
    "logLik.pkgload_shadow_generic <- function(object, ...) 1",
    file.path(path, "R", "methods.R")
  )

  load_all(path, quiet = TRUE)
  defer({
    if ("testS3shadow" %in% loadedNamespaces()) {
      unregister("testS3shadow")
    }
  })
  local_bindings(logLik = 0, .env = globalenv())

  x <- structure(list(), class = "pkgload_shadow_generic")
  expect_identical(stats::logLik(x), 1)
  unregister("testS3shadow")
  expect_null(utils::getS3method("logLik", "pkgload_shadow_generic", TRUE))
})
