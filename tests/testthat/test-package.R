local_load_all_quiet()

test_that("pkg_path() preserves errors from the lazy rprojroot import", {
  fn <- pkg_path
  environment(fn) <- new.env(parent = environment(fn))
  rlang::env_bind_lazy(
    environment(fn),
    rprojroot_find_package_root_file = rlang::abort(
      "Cannot load rprojroot",
      class = "test_import_error"
    )
  )

  expect_error(fn(), class = "test_import_error")
})

test_that("it can load from outside of package root", {
  expect_false('testHooks' %in% loadedNamespaces())
  load_all(file.path("testHooks"))

  expect_true('testHooks' %in% loadedNamespaces())
  expect_true(is_dev_package("testHooks"))

  unload(file.path("testHooks"))
  expect_false('testHooks' %in% loadedNamespaces())
})
