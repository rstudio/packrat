test_that("with_extlib successfully works with no packages provided", {
  skip_on_cran()

  ## Make sure packrat mode is off
  if (packrat:::isPackratModeOn()) {
    packrat::off()
  }

  orig_libs <- packrat:::getLibPaths()
  .libPaths(c(test_path("packages"), orig_libs))
  on.exit(.libPaths(orig_libs), add = TRUE)

  expect_identical(packageVersion("bread"), package_version("1.0.0"))

  proj_dir <- withr::local_tempdir()

  # don't use packrat::on so we can avoid the initialization step
  packrat:::setPackratModeOn(
    project = proj_dir,
    auto.snapshot = FALSE,
    clean.search.path = FALSE
  )
  withr::defer(if (packrat:::isPackratModeOn()) packrat::off())

  expect_identical(
    packrat::with_extlib(expr = packageVersion("bread")),
    package_version("1.0.0")
  )

  packrat::off()
})

test_that("with_extlib test does not leave a packrat directory in tests/testthat", {
  expect_false(dir.exists(test_path("packrat")))
})
