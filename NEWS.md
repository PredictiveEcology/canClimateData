# canClimateData (development version)

# canClimateData 1.2.0

- Requires climateData >= 3.0.0 (climateData#45), whose default data are the 1 arcmin
  release (`cna-v7.70-1arcmin`; cells about 1.85 km north to south). Default runs build their
  climate layers from it, so the layers change; the data release is in the `Cache()` key, so 3
  arcmin layers already in the cache are not reused. Downloads to `inputPath(sim)/climate` are
  about 6 times larger. To keep the 3 arcmin release, set
  `options(climateData.resolution = "3arcmin")` in the R session that runs the simulation.
- Requires climateData >= 2.3.0, whose tile index is the `cna-v7.70-3arcmin` data release:
  every archive rebuilt with ClimateNA v7.70, historical years to 2025, and radiation (`rsds`)
  for every year and scenario (climateData#39). climateData 2.3.0 downloads the archives over
  HTTPS from a public bucket on Arbutus, the Digital Research Alliance of Canada's object
  storage, so the module no longer needs googledrive.
- The `Cache()` of `prepClimateLayers()` in `Init()` includes `climateDataRelease()$release_id`
  in its key. A new data release replaces the archives behind the same variables, years and
  study area; without it, layers built from the earlier archives came back from the cache.
- `historicalClimateYears` now defaults to `1991:2025` (was `1991:2022`). Default runs use the
  2023-2025 data, so their historical climate layers change.
- Fixed: with caching on, the climate raster files kept the layer names `prepClimateLayers()` gave them (e.g. `MDC_historical_1991`); only the objects had the new names (`year1991`). `Init()` now writes the new names into the files it does not rewrite, in place (`terra::update()`), once, so no second copy is made.
- Fixed: with `outputDir` set, the cached climate preparation still ignored the output folder, so a cache entry made with the per-run folder was hit and its rasters were restored under each run's `outputPath()`, not in `outputDir`. `outputDir` is now part of the cache key when set; the default (per-run folder) is unchanged.
- Fixed: with `projectedType = "hindcast"`, each run writes its sampled projected stack in its own
  `outputPath(sim)/climate/<release_id>` folder. It was written beside the source, so with a
  shared `outputDir` every run wrote the same file and the next run's sample overwrote it.
- Fixed: hindcast runs sharing a cache (and an output folder) got the first run's sampled years,
  whatever their seed: reproducible gave two subsets of one file, with the same layer names, the
  same digest. Requires reproducible >= 3.2.1.9095, which fixes it
  (PredictiveEcology/reproducible#697).

# canClimateData 1.1.1

- Fixed: `projectedType = "hindcast"` failed in `Init()` with "object 'projected_yrs' not found",
  because `projected_yrs` was only defined inside `.inputObjects()`. Hindcast layers are now
  sampled and named using `P(sim)$projectedClimateYears`.

- Fixed: the `Cache()` of `prepClimateLayers()` in `Init()` (canClimateData.R) named the module's local variables (`climatePath`, `climatePathOut`) in `omitArgs` instead of the function's formal arguments (`srcdir`, `dstdir`), so nothing was omitted and the folder paths stayed in the cache key. Changing the input or output folder (a new per-study-area folder, a different mount on another machine) re-prepared the climate data. The cache key changes, so every study area re-prepares its climate data once. The result is file-backed under `dstdir`; `reproducible` restores it under the current `outputPath` (or the cache) on a hit, so omitting `dstdir` is safe.

- Fixed: with `options(reproducible.useCache = FALSE)`, `Init()` again writes
  `historicalClimateRasters` and `projectedClimateRasters` to new files with the renamed layers.
  1.1.0 relied on `Cache()` to restore layer names, which does nothing when caching
  is off, so the files on disk kept the old names. Multi-layer stacks are rewritten band-interleaved
  in 256 x 256 tiles, the layout climateData#33 proposes for `prepClimateLayers()`, so one year's
  layer can be read without decompressing the others.

# canClimateData 1.1.0

canClimateData now uses the current climateData package to prepare its climate layers. It can run hindcasts as well as forecasts, it returns historical and projected climate as named lists, and a shared output folder can be set for climate files. The manual was updated, with links for exploring and comparing climate scenarios.

The module no longer writes a second copy of every climate layer to disk. That copy took roughly 2.3 GB per climate variable per study area. Climate normals now have the right layer names, and hindcasts sample historical years correctly. The minimum versions of climateData and reproducible were raised to pick up fixes to monthly precipitation and to layer smoothing. Climate layers cached by earlier versions are rebuilt once.

- Floors raised to climateData >= 2.2.3.9008 (cells whose 12 monthly PPT values are all 0 become NA) and reproducible >= 3.2.1.9060 (`postProcessTo()` no longer forces `terraOptions(memfrac = 0)`, which smoothed every climate layer). The `init` event's cache key includes reqdPkgs, so cached climate layers built before these fixes are rebuilt once instead of being restored.

- Fixed: `Init()` (canClimateData.R) rewrote both `historicalClimateRasters` and
  `projectedClimateRasters` to disk after renaming their layers, even though
  `historicalClimateRasters` is never subset and the renamed, in-memory stack is already
  correct. `reproducible::Cache()` restores a file-backed SpatRaster's layer names from
  its cache tags, so the rewrite (and the second cached copy it produced) was unnecessary
  and wrote roughly 2.3 GB per climate variable per study area (about 9 GB per fireSense
  ELF). The rewrite is now kept only for `projectedClimateRasters` under hindcast, where
  `terra::subset()` samples layers with replacement and out of order, which `Cache()`
  cannot reliably restore on its own when the layer count is unchanged.
