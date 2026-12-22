local_load_all_quiet()

load_all("testS4sort")
classes <- methods::getClasses(ns_env('testS4sort'))


test_that("Example classes are not topologically sorted", {
  ## there are some superclasses of the first class
  ## later in the list
  superclasses <- extends(getClass(classes[1]))[-1]
  expect_true(any(superclasses %in% classes[-1]))
})

test_that("topological sorting s4 classes", {
  sorted_classes <- sort_s4classes(classes, 'testS4sort')

  for (idx in seq_along(classes)) {
    ## for each class in the sorted list
    ## all its superclasses are before
    superclasses <- extends(getClass(sorted_classes[idx]))
    expect_true(all(superclasses %in% head(sorted_classes, idx)))
  }
})

test_that("sorting extreme cases", {
  ## no classes to sort
  classes <- vector('character', 0)
  expect_identical(classes, sort_s4classes(classes, 'testS4sort'))

  ## only one class to sort
  classes <- "A"
  expect_identical(classes, sort_s4classes(classes, 'testS4sort'))
})

test_that("topological sorting checks all superclasses, including unions (#310)", {
  pkg <- withr::local_tempdir()
  dir.create(file.path(pkg, "R"))
  writeLines(
    c(
      "Package: testS4sortUnion",
      "Version: 0.1",
      "Title: Test package for sorting S4 unions",
      "Description: Test package for sorting S4 unions.",
      "Imports: methods, stats4"
    ),
    file.path(pkg, "DESCRIPTION")
  )
  writeLines(
    c(
      "import(methods)",
      "importClassesFrom(stats4, mle)",
      "exportClasses(X, XOrMle)"
    ),
    file.path(pkg, "NAMESPACE")
  )
  writeLines(
    c(
      'setOldClass("X")',
      'setClassUnion("XOrMle", c("X", "mle"))'
    ),
    file.path(pkg, "R", "classes.R")
  )

  stats4_loaded <- is_loaded("stats4")
  withr::defer({
    if (is_loaded("testS4sortUnion")) {
      unload("testS4sortUnion")
    }
    if (!stats4_loaded && is_loaded("stats4")) {
      unloadNamespace("stats4")
    }
  })

  load_all(pkg)
  sorted <- sort_s4classes(c("X", "XOrMle"), "testS4sortUnion")

  expect_identical(sorted, c("XOrMle", "X"))
})

# cleanup
unload('testS4sort')
