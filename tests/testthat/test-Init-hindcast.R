## Init() used `projected_yrs` for hindcasts, which is only defined inside .inputObjects(), so
## projectedType = "hindcast" failed with "object 'projected_yrs' not found". This runs the real
## Init(), so it fails on the code before the fix.

test_that("Init() with projectedType = 'hindcast' samples one layer per projected year", {
  for (useCache in c(FALSE, TRUE)) {
    path <- withr::local_tempdir()
    withr::with_options(
      list(
        reproducible.useCache = useCache,
        reproducible.useNewDigestAlgorithm = 2,
        reproducible.cachePath = file.path(path, "cache")
      ),
      {
        sim <- runInit(
          path = path,
          projectedType = "hindcast",
          params = list(projectedClimateYears = 2011:2015)
        )
      }
    )
    projMDC <- sim$projectedClimateRasters$MDC
    lbl <- paste("projected MDC, useCache =", useCache)
    expect_identical(names(projMDC), paste0("year", 2011:2015), label = lbl)
    expect_identical(
      fileLayerNames(projMDC),
      paste0("year", 2011:2015),
      label = paste("file behind", lbl)
    )
  }
})

## Hindcast runs that share `outputDir` each sample their own years. The sampled projected stack
## was written beside its source, in the shared folder, under the same name for every run, so
## one run's file was overwritten by the next run's sample. Each run now writes it in its own
## `outputPath(sim)/climate/<release_id>`, the layout prepClimateLayers() gives `dstdir`.
test_that("hindcast runs sharing outputDir write their projected stacks in their own folders", {
  withr::local_options(reproducible.useCache = FALSE, reproducible.useNewDigestAlgorithm = 2)
  shared <- withr::local_tempdir()
  paths <- c(withr::local_tempdir(), withr::local_tempdir())
  srcs <- vapply(paths, function(p) {
    sim <- runInit(path = p, projectedType = "hindcast",
                   params = list(outputDir = shared, projectedClimateYears = 2011:2015))
    terra::sources(sim$projectedClimateRasters$MDC)
  }, character(1))
  runDirs <- file.path(paths, "climate", climateData::climateDataRelease()$release_id)
  expect_identical(normalizePath(dirname(srcs)), normalizePath(runDirs))
})

## Hindcast runs that share a cache sampled their own years, but the cached rewrite of the
## projected stack gave every run the first run's sample: reproducible digested two subsets of
## one file, with the same layer names, the same (fixed in reproducible 3.2.1.9095). Runs in
## different folders have different keys anyway (the folder is an argument), so these share one.
test_that("hindcast runs with different seeds and a shared cache keep their own samples", {
  withr::local_options(reproducible.useCache = TRUE, reproducible.useNewDigestAlgorithm = 2,
                       reproducible.cachePath = withr::local_tempdir())
  path <- withr::local_tempdir()
  vals <- lapply(1:2, function(i) {
    withr::with_seed(i, {
      sim <- runInit(path = path, projectedType = "hindcast",
                     params = list(projectedClimateYears = 2011:2040))
    })
    terra::values(sim$projectedClimateRasters$MDC)
  })
  expect_false(identical(vals[[1]], vals[[2]]))
})
