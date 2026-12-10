defineModule(sim, list(
  name = "canClimateData",
  description = paste(
    "Prepares projected and historical climate data for fitting and predicting fires,",
    "and calculating climate effects on forest growth and mortality."
  ),
  keywords = "",
  authors = c(
    person("Ian", "Eddy", email = "ian.eddy@nrcan-rncan.gc.ca", role = "aut"),
    person("Alex M", "Chubaty", email = "achubaty@for-cast.ca", role = c("aut", "cre")),
    person("Eliot", "McIntire", email = "eliot.mcintire@nrcan-rncan.gc.ca", role = "aut"),
    person("Tati", "Micheletti", email = "tati.micheletti@gmail.com", role = "ctb")
  ),
  childModules = character(0),
  version = list(canClimateData = "1.2.0.9001"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = deparse(list("README.md", "canClimateData.Rmd")),
  loadOrder = list(before = "climateYear"),
  reqdPkgs = list("archive", "digest", "geodata", "httr2", "purrr",
                  "R.utils", "sf", "spatialEco", "terra",
                  "dbplyr", # needed for prepClimateLayers
                  "PredictiveEcology/climateData@development (>= 3.0.0.9000)",
                  "PredictiveEcology/fireSenseUtils@development (>= 0.0.5.9046)",
                  "PredictiveEcology/LandR@development (>= 1.1.0.9064)",
                  "PredictiveEcology/reproducible@development (>= 3.2.1.9095)",
                  "PredictiveEcology/SpaDES.core@development (>= 3.2.1.9070)",
                  "PredictiveEcology/SpaDES.tools@development (>= 2.0.4.9002)"),
  parameters = rbind(
    defineParameter("bufferDist", "numeric", 20000, NA, NA,
                    paste("Distance (m) to buffer `studyArea` and `rasterToMatch`",
                          "to mitigate edge effects for simulation.")),
    defineParameter("climateGCM", "character", "CNRM-ESM2-1", NA, NA,
                    paste("Global Circulation Model to use for climate projections:",
                          "currently 'CanESM5' or 'CNRM-ESM2-1'.")),
    defineParameter("climateSSP", "numeric", 370, NA, NA,
                    paste("SSP emissions scenario for `climateGCM`: one of 245, 370, or 585.")),
    defineParameter("historicalClimatePeriod", "character", c("1951_1980", "1981_2010"), NA, NA,
                    paste("period to use for historical climate normals",
                          "if `climateVariables` not supplied.")),
    defineParameter("historicalClimateYears", "numeric", 1991:2025, NA, NA,
                    paste("range of years captured by the historical climate data",
                          "if `climateVariables` not supplied.")),
    defineParameter("outputDir", "character", NA_character_, NA, NA,
                    paste("Directory path for prepared climate data rasters.",
                          "User should specify a shared directory",
                          "(e.g., when running multiple simulation replicates)",
                          "to avoid multiple copies of the climate data.",
                          "If not specified by the user, a subdirectory of the simulation output",
                          "directory will be used (i.e., `file.path(outputPath(sim), 'climate')`.",
                          "Event cache keys hold this value as given, so a different folder",
                          "is a different key, and a machine-specific prefix is part of it.",
                          "To let the same folder match on another machine, pass",
                          "`reproducible::asPath(dir, nParentDirs)`: the key then holds only",
                          "`dir`'s last `nParentDirs + 1` components, e.g.",
                          "`asPath(dir, 2)` for `<hindcast>/<ELF>/climate`.")),
    defineParameter("projectedClimatePeriod", "character", NULL, NA, NA,
                    paste("period to use for projected climate normals",
                          "if `climateVariables` not supplied.")),
    defineParameter("projectedClimateYears", "numeric", 2017:2100, NA, NA,
                    paste("range of years captured by the projected climate data",
                          "if `climateVariables` not supplied.",
                          "Starts in 2017 because the projected archive for tile 39",
                          "(CNRM-ESM2-1 ssp370) lacks 2013-2016, and observed climate",
                          "now covers 1901-2025, so earlier projections are not needed.")),
    defineParameter("projectedType", "character", "forecast", NA, NA,
                    paste("one of 'forecast' or 'hindcast' to prepare either projected future,",
                          "or sampled historical data for hindcast studies, respectively.")),
    defineParameter("quickCheck", "logical", TRUE, NA, NA,
                    paste("`prepClimateData` uses `prepInputs` internally; set this to `TRUE` to avoid",
                          "the slow process of digesting potentially MANY files.",
                          "This will use `file.size` only, if `TRUE`.")),
    defineParameter(".studyAreaName", "character", NA_character_, NA, NA,
                    paste("User-defined label for the current study area.",
                          "If `NA`, a hash of `studyArea` will be used.")),
    defineParameter(".plotInitialTime", "numeric", NA, NA, NA,
                    "Describes the simulation time at which the first plot event should occur."),
    defineParameter(".plotInterval", "numeric", NA, NA, NA,
                    "Describes the simulation time interval between plot events."),
    defineParameter(".saveInitialTime", "numeric", NA, NA, NA,
                    "Describes the simulation time at which the first save event should occur."),
    defineParameter(".saveInterval", "numeric", NA, NA, NA,
                    "This describes the simulation time interval between save events."),
    defineParameter(".useCache", "logical", FALSE, NA, NA,
                    paste("Should this entire module be run with caching activated?",
                          "This is generally intended for data-type modules, where stochasticity",
                          "and time are not relevant."))
  ),
  inputObjects = bindrows(
    expectsInput("climateVariables", "list",
                 paste("a list, named by climate variable using `'projected_'` or `'historical_'`",
                       "prefixes, with each list element containing a list of three arguments:",
                       "`vars` - the raw variables used to derive the target variable;",
                       "`fun` - the quoted function used to derive the target variable, where",
                       "`'quote(calcAsIs)'` denotes target variables that ARE the raw variable;",
                       "and `dots` - additional arguments passed to `fun`.",
                       "See `.inputObjects` for examples of how to build this object,",
                       "and `?climateData::prepClimateLayers` for how it is used.",
                       "The GCM, SSP, and selected years, whether projected or historical,",
                       "are set by module parameters and must be identical for all variables.",
                       "See also <https://climatena.ca/Help2#_var> for all available climate variables."),
                       sourceURL = NA),
    expectsInput("climateYearRecord", "data.table",
                 desc = paste("Optional, for rerunning this module on a finished run whose simulation years",
                              "are not calendar years (e.g. NRV): that run's record (`simYear`, `climateYear`)",
                              "of the climate year used in each simulation year, from the `climateYear` module.",
                              "When supplied, those climate years, not `times`, are checked against the years",
                              "this module prepares. In a normal run `climateYear` writes it after this",
                              "module's `init`, so it is not read."),
                 sourceURL = NA),
    expectsInput("rasterToMatch", "SpatRaster",
                 desc = "template raster corresponding to `studyArea`.", sourceURL = NA),
    expectsInput("studyArea", "sf",
                 desc = "study area used for simulation (buffered to mitigate edge effects)",
                 sourceURL = NA)
  ),
  outputObjects = bindrows(
    createsOutput("historicalClimateRasters", "list",
                  desc = "list of a single raster stack - historical MDC calculated from ClimateNA data"),
    createsOutput("projectedClimateRasters", "list",
                  desc = "list of a single raster stack - projected MDC calculated from ClimateNA data")
  )
))

## event types
#   - type `init` is required for initialization

doEvent.canClimateData = function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      ### check for more detailed object dependencies:
      ### (use `checkObject` or similar)

      # do stuff for this event
      sim <- Init(sim)

      # schedule future event(s)
      sim <- scheduleEvent(sim, P(sim)$.plotInitialTime, "canClimateData", "plot")
      sim <- scheduleEvent(sim, P(sim)$.saveInitialTime, "canClimateData", "save")
    },
    warning(paste("Undefined event type: \"", current(sim)[1, "eventType", with = FALSE],
                  "\' in module \'", current(sim)[1, "moduleName", with = FALSE], "\'", sep = ""))
  )
  return(invisible(sim))
}

## event functions ----------------------------------------------------------------------------

## Which of "historical"/"projected" climate raster stacks need to be rewritten to disk
## with their updated layer names. With caching off, `Cache()` is skipped and nothing restores
## the renamed layers, so both are written. With caching on, `reproducible::Cache()` restores a
## file-backed SpatRaster's layer names from its cache tags, so only `projectedClimateRasters`
## under hindcast is written: it is subset with replacement (repeated, out-of-order layers),
## which `Cache()` cannot reliably restore when the layer count is unchanged. The tags are in the
## cache, not in the files, so the stacks that are not rewritten get their names written into
## their files in place (`writeLayerNamesInPlace()`).
climateRastersToRewrite <- function(projectedType,
                                    useCache = getOption("reproducible.useCache", TRUE)) {
  if (isFALSE(as.logical(useCache))) return(c("historical", "projected"))
  if (identical(projectedType, "hindcast")) "projected" else character(0)
}

## The simulation years a rerun serves: the load times of its inputs (`inputs(sim)`; `alreadyRun`
## loads each saved output of the finished run at its save time) within `start`-`end`; all of
## `start`-`end` if there are none.
rerunSimYears <- function(inputs, start, end) {
  lt <- as.numeric(inputs$loadTime)
  yrs <- sort(unique(floor(lt[!is.na(lt) & lt >= start & lt <= end])))
  if (length(yrs)) yrs else seq(floor(start), floor(end))
}

## `climateVariables` with the years of each element replaced by the climate years `record`
## (`simYear`, `climateYear`) holds for `simYears`: historical up to the latest historical year,
## projected after. Elements by period (normals) are left alone, and so are those whose `fun` needs
## consecutive years from their own first year (`calcCumMDC`: each year starts from the previous
## October's drought code), whose values would otherwise differ from the finished run's.
climateVarsForRecord <- function(climateVariables, record, simYears) {
  missingYrs <- setdiff(simYears, record$simYear)
  if (length(missingYrs))
    stop("canClimateData: `climateYearRecord` has no climate year for simulation year(s) ",
         paste(missingYrs, collapse = ", "), call. = FALSE)
  climYrs <- sort(unique(record$climateYear[record$simYear %in% simYears]))
  latest <- latestHistoricalYear()
  lapply(climateVariables, function(v) {
    if (identical(v$fun, quote(calcCumMDC))) return(v)
    if (!is.null(v$.dots$historical_years)) v$.dots$historical_years <- climYrs[climYrs <= latest]
    if (!is.null(v$.dots$future_years)) v$.dots$future_years <- climYrs[climYrs > latest]
    v
  })
}

## Write each raster's layer names into the file behind it, in place (no copy), when the file's
## names differ; a file already carrying them is not touched, so it changes once, on the first
## run, and later cache keys that digest it stay the same. In-memory rasters and rasters from
## several files are left as they are.
writeLayerNamesInPlace <- function(rasters) {
  lapply(rasters, function(x) {
    src <- terra::sources(x)
    if (length(src) == 1 && nzchar(src) && !identical(names(terra::rast(src)), names(x))) {
      terra::update(x, names = TRUE)
    }
    x
  })
}

## Write each raster to a new file so the file carries the updated layer names: beside its
## source, or in `dir` when given.
## Multi-layer stacks are written band-interleaved in 256 x 256 tiles, the layout climateData#33
## proposes for climateData::prepClimateLayers() (its `climateStackGdalOptions()`), so reading one
## year's layer does not decompress every layer. With GDAL's default (pixel-interleaved 1-row
## strips), that read took 1.6 s instead of 0.04 s for a 90-layer, 1000 x 1000 test stack.
writeUpdatedLayerNames <- function(rasters,
                                   gdal = c("INTERLEAVE=BAND", "TILED=YES",
                                            "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
                                   dir = NULL) {
  lapply(rasters, function(x) {
    f <- .suffix(terra::sources(x), "updated")
    if (!is.null(dir)) f <- file.path(dir, basename(f))
    terra::writeRaster(x, f, overwrite = TRUE, gdal = if (terra::nlyr(x) > 1) gdal)
  })
}

Init <- function(sim) {
  ## A rerun of a finished run in model years (NRV) supplies that run's `climateYearRecord`: the
  ## climate years that run used at the times its outputs are loaded here, and only those, are
  ## prepared, whatever years `climateVariables` names. In a normal run the record does not exist yet
  ## here (`climateYear` writes it, after this `init`; see `loadOrder`), so it is not read.
  climateVars <- sim$climateVariables
  rec <- sim$climateYearRecord
  if (NROW(rec)) {
    climateVars <- climateVarsForRecord(climateVars, rec, rerunSimYears(inputs(sim), start(sim), end(sim)))
  } else {
    ## When this module builds `climateVariables` it fetches `historicalClimateYears` and
    ## `projectedClimateYears`, so the run's start must fall within those. A supplied
    ## `climateVariables` has years this module cannot read, so only calendar years are required.
    ## (`.inputObjects` sets the flag; it does not run when every input was supplied.)
    fromParams <- isTRUE(mod$climateVariablesFromParams)
    checkCalendarYears(start(sim), end(sim), module = "canClimateData",
                       years = if (fromParams)
                         c(P(sim)$historicalClimateYears, P(sim)$projectedClimateYears),
                       hint = if (fromParams) {
                         "Set `times` inside those years, or change `historicalClimateYears`/`projectedClimateYears`."
                       } else {
                         "`climateVariables` was supplied, so its years are not known here: set `times` to calendar years."
                       })
  }
  stopifnot(P(sim)$projectedType %in% c("forecast", "hindcast"))

  ## separate intermediate outputs from raw inputs, to reduce file conflicts on shared drives
  climatePath <- file.path(inputPath(sim), "climate") |> checkPath(create = TRUE) |> asPath(1)
  # climatePath <- file.path(inputPath(sim), "climate", Par$.studyAreaName) |> checkPath(create = TRUE) |> asPath(1)
  sharedOut <- !(is.null(P(sim)$outputDir) || is.na(P(sim)$outputDir))
  climatePathOut <- if (sharedOut) {
    file.path(P(sim)$outputDir) |> checkPath(create = TRUE) |> asPath(1)
  } else {
    file.path(outputPath(sim), "climate") |> checkPath(create = TRUE) |> asPath(1)
  }

  if (is.na(P(sim)$.studyAreaName)) {
    ## use unique hash as study area name
    P(sim, ".studyAreaName") <- studyAreaName(sim$studyArea)
  }

  ## ensure this matches mod$targetCRS defined in .inputObjects !!
  mod$targetCRS <- paste("+proj=lcc +lat_1=49 +lat_2=77 +lat_0=0 +lon_0=-95",
                         "+x_0=0 +y_0=0 +units=m +no_defs +ellps=GRS80 +towgs84=0,0,0")

  availableGCMs <- available("future")[["gcms"]]
  if (!P(sim)$climateGCM %in% availableGCMs) {
    stop("Invalid climate model specified.\n",
         "climateGCM should be one of: ", paste(availableGCMs, collapse = ", "), ".")
  }

  availableSSPs <- available("future")[["ssps"]]
  if (!P(sim)$climateSSP %in% availableSSPs) {
    stop("Invalid SSP scenario for climate model ", P(sim)$climateGCM, "_ssp", P(sim)$climateSSP, ".\n",
         "climateSSP should be one of: ", paste(availableSSPs, collapse = ", "), ".")
  }

  digestSA_RTM <- .robustDigest(list(sim.studyArea = sim$studyArea,
                                     sim.rasterToMatch = sim$rasterToMatch))
  # This was removed May 2025; seemed to have no use
  # sim$studyArea$studyAreaName <- paste0(P(sim)$.studyAreaName, collapse = "_") ## makes it a data.frame

  stopifnot(getOption("reproducible.useNewDigestAlgorithm") == 2)

  ## PREPARE CLIMATE LAYERS
  GCM <- P(sim)$climateGCM
  SSP <- P(sim)$climateSSP

  climateRasters <- prepClimateLayers(
    climateVarsList = climateVars,
    srcdir = climatePath,    ## 'src' holds raw inputs: the archives climateData downloads
    dstdir = climatePathOut, ## 'dst' is the place for intermediate + final outputs
    gcm = GCM,
    ssp = SSP,
    cl = NULL, ## TODO: allow user to pass their own cl object to module
    studyArea = sim$studyArea,
    studyAreaName = P(sim)$.studyAreaName,
    rasterToMatch = sim$rasterToMatch,
    currentModuleName = "canClimateData"
  ) |>
    Cache(
      ## dstdir is keyed only for a shared outputDir: omitted, an entry made with the per-run
      ## default would be hit and its files restored under outputPath(sim), leaving outputDir unused
      omitArgs = c("srcdir", if (!sharedOut) "dstdir"),
      ## a new data release replaces the archives behind the same arguments
      .cacheExtra = climateData::climateDataRelease()$release_id,
      useCloud = Par$.useCloud
    ) ## TODO: improve use of cache

  ## rename list elements and layers to match expected names downstream
  names(climateRasters) <- names(sim$climateVariables)

  #rename normals with period prefix and annuals with year prefix
  #3 for annual, 8? for normal
  last4 <- function(x, nCharByVar = 3) substr(x, nchar(x) - nCharByVar, nchar(x))
  fixNames <- function(rstack, preFix, nCharByVar){
    terra::set.names(rstack, paste0(preFix, last4(names(rstack), nCharByVar)))
    return(rstack)
  }

  normals <- grep("normal", names(sim$climateVariables))
  climateRasters[normals] <- lapply(climateRasters[normals], 
                                    fixNames, preFix = "period", nCharByVar = 8)
  annuals <- grep("normal", names(sim$climateVariables), invert = TRUE)
  climateRasters[annuals] <- lapply(climateRasters[annuals], 
                                    fixNames, preFix = "year", nCharByVar = 3)


  historicalClimateRasters <- climateRasters[grep(pattern = "historical_",
                                                  x = names(climateRasters))]
  names(historicalClimateRasters) <- gsub(pattern = "historical_", replacement = "",
                                          x = names(historicalClimateRasters))
  projectedClimateRasters <- climateRasters[grep(pattern = "projected_",
                                                 x  = names(climateRasters))]
  names(projectedClimateRasters) <- gsub(pattern = "projected_", replacement = "",
                                         x = names(projectedClimateRasters))

  ## sample use historical layers for use with hindcasting
  if (P(sim)$projectedType == "hindcast") {
    projectedClimateRasters <- sampleHindcastLayers(
      projectedClimateRasters,
      years = P(sim)$projectedClimateYears
    )
  }
  ## save updated layer names to disk where `Cache()` won't restore them;
  ## see `climateRastersToRewrite()` above for why.
  toRewrite <- climateRastersToRewrite(P(sim)$projectedType)
  if ("historical" %in% toRewrite) {
    ## only when caching is off, so no `Cache()` here
    historicalClimateRasters <- writeUpdatedLayerNames(historicalClimateRasters)
  } else {
    historicalClimateRasters <- writeLayerNamesInPlace(historicalClimateRasters)
  }
  if ("projected" %in% toRewrite) {
    ## each hindcast run samples its own years: write them in the run's own folder, laid out as
    ## prepClimateLayers() lays out dstdir. Beside the source, in a shared `outputDir`, every
    ## run would write the same file name, and the next run's sample would overwrite this one.
    runClimatePath <- file.path(outputPath(sim), "climate",
                                climateData::climateDataRelease()$release_id) |>
      checkPath(create = TRUE)
    projectedClimateRasters <- writeUpdatedLayerNames(projectedClimateRasters,
                                                      dir = runClimatePath) |> Cache()
  } else {
    projectedClimateRasters <- writeLayerNamesInPlace(projectedClimateRasters)
  }

  sim$historicalClimateRasters <- historicalClimateRasters
  sim$projectedClimateRasters <- projectedClimateRasters

  return(invisible(sim))
}

## For hindcasts: sample historical layers (with replacement), one per projected year, and name
## them by those years. The same sampled layers are used for each climate variable.
sampleHindcastLayers <- function(rasters, years) {
  rndsmp <- sample(x = seq(terra::nlyr(rasters[[1]])), size = length(years), replace = TRUE)
  lapply(rasters, function(x) {
    z <- terra::subset(x, rndsmp)
    terra::set.names(z, paste0("year", years))
    z
  })
}

.inputObjects <- function(sim) {
  cacheTags <- c(currentModule(sim), "function:.inputObjects")
  dPath <- inputPath(sim) |> asPath(1)
  message(currentModule(sim), ": using dataPath '", dPath, "'.")

  # ! ----- EDIT BELOW ----- ! #

  ## TODO: ensure defaults work using terra/sf
  mod$targetCRS <- paste("+proj=lcc +lat_1=49 +lat_2=77 +lat_0=0 +lon_0=-95",
                         "+x_0=0 +y_0=0 +units=m +no_defs +ellps=GRS80 +towgs84=0,0,0")

  if (!suppliedElsewhere("studyArea", sim)) {
    ## random study area spanning portions of NE AB and NW SK
    sim$studyArea <- terra::vect(cbind(-110, 58), crs = "epsg:4326") |>
      SpaDES.tools::randomStudyArea(size = 5e10) |>
      sf::st_as_sf() |>
      sf::st_transform(mod$targetCRS) |>
      sf::st_buffer(P(sim)$bufferDist)
  }

  if (is.na(P(sim)$.studyAreaName)) {
    ## use unique hash as study area name
    P(sim, ".studyAreaName") <- studyAreaName(sim$studyArea)
  }

  if (!suppliedElsewhere("rasterToMatch", sim)) {
    sim$rasterToMatch <- Cache(LandR::prepInputsLCC,
                               year = 2005,
                               studyArea = sim$studyArea,
                               destinationPath = dPath,
                               useCache = ".inputObjects" %in% P(sim)$.useCache,
                               filename2 = NULL)
    writeRaster(sim$rasterToMatch, file.path(dPath, paste0(P(sim)$.studyAreaName, "_rtm.tif")),
                datatype = "INT1U", overwrite = TRUE)
  }

  mod$climateVariablesFromParams <- !suppliedElsewhere("climateVariables", sim)
  if (mod$climateVariablesFromParams) {
    historical_prd <- P(sim)$historicalClimatePeriod
    historical_yrs <- P(sim)$historicalClimateYears
    projected_yrs <- P(sim)$projectedClimateYears
    projected_prd <- P(sim)$projectedClimatePeriod ## currently not used

    if (P(sim)$projectedType == "forecast") {
      sim$climateVariables <- list(
        historical_CMI_normal = list(
          vars = "historical_CMI_normal",
          fun = quote(calcAsIs),
          .dots = list(historical_period = historical_prd)
        ),
        historical_MDC = list(
          vars = c(sprintf("historical_PPT%02d", 4:9), sprintf("historical_Tmax%02d", 4:9)),
          fun = quote(calcMDC),
          .dots = list(historical_years = historical_yrs)
        ),
        projected_MDC = list(
          vars = c(sprintf("future_PPT%02d", 4:9), sprintf("future_Tmax%02d", 4:9)),
          fun = quote(calcMDC),
          .dots = list(future_years = projected_yrs)
        )
      )
    } else if (P(sim)$projectedType == "hindcast") {
      sim$climateVariables <- list(
        historical_CMI_normal = list(
          vars = "historical_CMI_normal",
          fun = quote(calcAsIs),
          .dots = list(historical_period = historical_prd)
        ),
        historical_MDC = list(
          vars = c(sprintf("historical_PPT%02d", 4:9), sprintf("historical_Tmax%02d", 4:9)),
          fun = quote(calcMDC),
          .dots = list(historical_years = historical_yrs)
        ),
        ## projected climate variables will be prepared from historical and sampled below
        projected_CMI = list(
          vars = "historical_CMI",
          fun = quote(calcAsIs),
          .dots = list(historical_years = historical_yrs)
        ),
        projected_MDC = list(
          vars = c(sprintf("historical_PPT%02d", 4:9), sprintf("historical_Tmax%02d", 4:9)),
          fun = quote(calcMDC),
          .dots = list(historical_years = historical_yrs)
        )
      )
    }
  }

  return(invisible(sim))
}
