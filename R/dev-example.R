#' Run a examples for an in-development function.
#'
#' `dev_example` is a replacement for `example`. `run_example`
#' is a low-level function that takes a path to an Rd file.
#'
#' @param topic Name or topic (or name of Rd) file to run examples for
#' @param quiet If `TRUE`, does not echo code to console.
#' @export
#' @family example functions
#' @examples
#' \dontrun{
#' # Runs installed example:
#' library("ggplot2")
#' example("ggplot")
#'
#' # Runs development example:
#' dev_example("ggplot")
#' }
dev_example <- function(topic, quiet = FALSE) {
  topic <- dev_help(topic)

  run_example(topic$path, quiet = quiet)
}

#' @rdname dev_example
#' @export
#' @param path Path to `.Rd` file
#' @param run_dontrun if `TRUE`, do run `\dontrun` sections in the Rd files.
#' @param run_donttest if `TRUE`, do run `\donttest` sections in the Rd files.
#' @param env Environment in which code will be run.
#' @param macros Custom macros to use to parse the `.Rd` file. See the
#'   `macros` argument of [tools::parse_Rd()]. If `NULL`, then the
#'   [tools::Rd2ex()] (and [tools::parse_Rd()]) default is used.
#' @param run,test Deprecated, see `run_dontrun` and `run_donttest` above.
run_example <- function(
  path,
  run_donttest = FALSE,
  run_dontrun = FALSE,
  env = new.env(parent = globalenv()),
  quiet = FALSE,
  macros = NULL,
  run,
  test
) {
  if (!missing(run)) {
    cli::cli_warn(
      "{.code run_example(run =)} is deprecated, please use {.code run_example(run_dontrun =)} instead"
    )
    run_dontrun <- run
  }
  if (!missing(test)) {
    cli::cli_warn(
      "{.code run_example(test =)} is deprecated, please use {.code run_example(run_donttest =)} instead"
    )
    run_donttest <- test
  }
  if (!file.exists(path)) {
    cli::cli_abort("The path {.path {path}} must exit.")
  }

  tmp <- tempfile(fileext = ".R")

  if (is.null(macros)) {
    tools::Rd2ex(
      path,
      out = tmp,
      commentDontrun = !run_dontrun,
      commentDonttest = !run_donttest
    )
  } else {
    tools::Rd2ex(
      path,
      out = tmp,
      commentDontrun = !run_dontrun,
      commentDonttest = !run_donttest,
      macros = macros
    )
  }

  if (file.exists(tmp)) {
    exprs <- fix_example_srcrefs(tmp)
    if (is.null(exprs)) {
      source(tmp, echo = !quiet, local = env, max.deparse.length = Inf)
    } else {
      source(
        exprs = exprs,
        echo = !quiet,
        local = env,
        max.deparse.length = Inf,
        spaced = TRUE
      )
    }
  }

  invisible(env)
}

fix_example_srcrefs <- function(path) {
  if (!isTRUE(getOption("keep.source"))) {
    return(NULL)
  }

  con <- file(path, encoding = getOption("encoding"))
  on.exit(close(con))
  lines <- readLines(con, warn = FALSE)
  if (!any(grepl("}) # examplesIf", lines, fixed = TRUE))) {
    return(NULL)
  }

  srcfile <- srcfilecopy(path, lines, file.mtime(path), isFile = TRUE)
  exprs <- parse(text = lines, srcfile = srcfile)
  fixed <- FALSE
  for (i in seq_along(exprs)) {
    expr <- exprs[[i]]
    if (
      !is_call(expr, "if", n = 2L) ||
        !is_call(expr[[3L]], "withAutoprint", n = 1L)
    ) {
      next
    }
    body <- expr[[3L]][[2L]]
    if (is_call(body, "{", n = 0L)) {
      # withAutoprint() assumes there is a source ref for the first expression.
      # Keep the outer source refs for echoing the original example.
      attr(body, "srcref") <- NULL
      exprs[[i]][[3L]][[2L]] <- body
      fixed <- TRUE
    }
  }
  if (fixed) exprs
}
