test_that("the rlang attach hook is registered once", {
  .has <- vapply(
    getHook(packageEvent("rlang", "attach")),
    function(f) isTRUE(attr(f, "nlmixr2save")),
    logical(1)
  )
  expect_equal(sum(.has), 1L)
})

test_that("`:=` works after rlang is attached after nlmixr2save", {
  skip_on_cran()
  skip_if_not_installed("rlang")
  skip_if_not_installed("withr")
  .skipIfNotInstalledBuild()
  .script <- tempfile(fileext = ".R")
  on.exit(unlink(.script), add = TRUE)
  writeLines(
    c(
      "suppressPackageStartupMessages(library(nlmixr2save))",
      "s0 <- search()",
      "suppressPackageStartupMessages(library(rlang))",
      "s <- search()",
      "rest <- setdiff(s0, c('.GlobalEnv', 'package:nlmixr2save'))",
      "stopifnot(identical(s, c('.GlobalEnv', 'package:nlmixr2save',",
      "  'package:rlang', rest)))",
      "stopifnot(environmentName(environment(`:=`)) == 'nlmixr2save')",
      "withr::with_tempdir({",
      "  x := 1 + 1",
      "  stopifnot(identical(x, 2), file.exists('x.rds'))",
      "})",
      # rlang's own `:=` in dynamic dots is unaffected
      "nm <- 'a'",
      "stopifnot(identical(list2(!!nm := 1), list(a = 1)))",
      "cat('ok')"
    ),
    .script
  )
  .out <- .runScript(.script)
  expect_equal(tail(.out, 1), "ok", info = paste(.out, collapse = "\n"))
})

test_that("rlang without a `:=` after S7 does not move nlmixr2save", {
  skip_on_cran()
  skip_if_not_installed("rlang")
  skip_if_not_installed("S7", "1.0.0")
  skip_if_not(":=" %in% getNamespaceExports("S7"), "S7 has no `:=`")
  skip_if_not_installed("withr")
  .skipIfNotInstalledBuild()
  .script <- tempfile(fileext = ".R")
  on.exit(unlink(.script), add = TRUE)
  writeLines(
    c(
      # S7's conflictRules() keep rlang's `:=` off the search path
      "suppressPackageStartupMessages({library(S7); library(nlmixr2save)})",
      "s0 <- search()",
      "suppressPackageStartupMessages(library(rlang))",
      "stopifnot(!exists(':=', as.environment('package:rlang'),",
      "  inherits = FALSE))",
      "stopifnot(identical(search(), append(s0, 'package:rlang', 1)))",
      "stopifnot(environmentName(environment(`:=`)) == 'nlmixr2save')",
      "withr::with_tempdir({x := 1 + 1; stopifnot(identical(x, 2))})",
      "cat('ok')"
    ),
    .script
  )
  .out <- .runScript(.script)
  expect_equal(tail(.out, 1), "ok", info = paste(.out, collapse = "\n"))
})
