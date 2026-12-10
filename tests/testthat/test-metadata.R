## The module's metadata is its public contract: a project using this module binds
## to these object names and classes. Renaming or retyping one breaks every caller,
## which is exactly the class of change the raster -> terra migration makes, so it is
## worth asserting here rather than discovering downstream.
##
## When a change is deliberate, update this file in the same commit and bump the
## module version to match: removed, renamed or retyped is a MAJOR bump.

test_that("module metadata parses", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_type(md, "list")
  expect_identical(md$name, moduleName)
})

test_that("inputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  inputs <- stats::setNames(md$inputObjects$objectClass, md$inputObjects$objectName)
  expect_identical(
    inputs[order(names(inputs))],
    c(climateVariables = "list",
      climateYearRecord = "data.table",
      rasterToMatch    = "SpatRaster",
      studyArea        = "sf")
  )
})

test_that("outputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  outputs <- stats::setNames(md$outputObjects$objectClass, md$outputObjects$objectName)
  expect_identical(
    outputs[order(names(outputs))],
    c(historicalClimateRasters = "list",
      projectedClimateRasters  = "list")
  )
})

## climateData's v7.70 data release runs historical years to 2025.
test_that("historicalClimateYears defaults to 1991-2025", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  p <- md$parameters
  expect_equal(p$default[[which(p$paramName == "historicalClimateYears")]], 1991:2025)
})

test_that("parameters are the expected names", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_identical(
    sort(md$parameters$paramName),
    sort(c(".plotInitialTime", ".plotInterval", ".saveInitialTime",
           ".saveInterval", ".studyAreaName", ".useCache", "bufferDist",
           "climateGCM", "climateSSP", "historicalClimatePeriod",
           "historicalClimateYears", "outputDir", "projectedClimatePeriod",
           "projectedClimateYears", "projectedType", "quickCheck"))
  )
})

test_that("projected climate years start in 2017", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  pars <- stats::setNames(md$parameters$default, md$parameters$paramName)
  expect_identical(pars[["projectedClimateYears"]], 2017:2100)
})
