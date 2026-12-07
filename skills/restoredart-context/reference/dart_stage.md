# The DART stage, from its own sources

Read before writing or revising methods prose about the DART stage, or before
quoting a DART run parameter anywhere.

**`RestoreDART_GIT/DART scripts_09032026/` became a usable methods source on 10 October 2026**, when
BEM added the RestoreDART-specific scripts to it, along with
`AI_SPEI_data_for_DART/DART Data and Methods.docx`. Before that the DART stage was describable only
in general terms. What they give:

- **The method chain, with citations.** ART supplies soil-geomorphic reference matching (Nauman and
  Duniway 2016); DART applies it to disturbance assessment (Nauman et al. 2017); the counterfactual
  is a synthetic control (Abadie et al. 2010) adapted to land treatments by Fick et al. (2021) and
  fitted as a Bayesian structural time-series model (Brodersen et al. 2015, package Brodersen and
  Hauser 2017). Fick et al. (2022) is the closest published antecedent and is **where the 1-5, 6-10,
  11-15, 16+ year bins come from** — it evaluated clearing-treatment responses at 5, 10 and 15 years
  post treatment.
- **Run parameters, from `params_conus_MASTER.R`:** `rad` 3000 m reference search radius, expanded
  by a further 3000 m up to `tries` = 4 times; `topn` = 100 reference pixels per treated pixel
  ranked by **Gower** distance over `filterVars` AND `topoVars` together (six soil properties at
  0-30 cm plus seventeen topographic covariates) — the CONUS modification, which differs from Fick
  et al. (2022), who matched on soil class first and then ranked on topography alone; `innerRad`
  100 m interior buffer, `buffer` 300 m, `trtYrBuff` 35 years clamped to [1986, last complete year].
  Masks: a reference raster, NLCD at 100 m mode, MTBS wildfire 1981-2022, with NLCD and MTBS applied
  **inside** treated areas as well.
- **The model, from `DART_pixelwise_modeling_RestoreDART.R`:** `AddLocalLevel` state component, a
  regression of the treated pixel on its reference pixels, `niter = 2000`, and
  `CausalImpact(bsts.model = mod.G, post.period.response = Ypost)` with **no `alpha` argument**, so
  the package default applies and the interval is **95%**. That settles the significance level,
  which `1_combine_filter_input_data.R` fixes the RULE for (`sig = lower > 0 | upper < 0`) but not
  the level.
- **The 100 m pixel.** `summarize_data()` groups by pixel, functional group and year and takes
  `mean(cover_value, na.rm = TRUE)`, so a 100 m DART pixel is the unweighted mean of the 30 m RAP
  cells inside it, NA-dropped rather than zero-filled. RAP comes from
  `rapr::get_rap(product = 'vegetation-cover', version = 'v3')`; BEM's call is that the release is
  **3.5**, that BOTH the Jones et al. (2018) and Allred et al. (2021) citations stay, and that the
  version is flagged for a co-author to confirm.

**The caveat that governs all of it.** `params_conus_MASTER.R` is the CONUS **template**.
`DARTRUN_Run_dart_conus_RestoreDART.R` sources `params_conus_RestoreDART.R` and
`dart_functions_conus_RestoreDART.R`, and **neither of those two files is in the directory**, so the
run may have overridden any value above. Every parameter quoted in the manuscript is flagged
co-author-check for exactly this reason. Ask GH or KY for the two missing files; with them the flags
come off.

**The climate covariates, from `DART Data and Methods.docx`**, which supersedes any description
written from `AI_SPEI_data_for_DART.py` alone. Two things it corrects. The aridity index is a
**daily** ratio of GRIDMET precipitation to grass reference evapotranspiration, averaged annually —
not a ratio of annual totals. And the 1 km extraction is **not 1 km data**: GRIDMET's native
resolution is about 4 km, the first export was at 4 km and returned missing values for polygons
smaller than a grid cell, so it was repeated at a 1 km scale after reprojection. The values carry no
information finer than 4 km, which matters if these covariates are ever used to explain
within-polygon variation. Both are polygon-level, not pixel-level. 1,541 polygon features,
1980-2020, extended through 2024.

Provenance in `AI_SPEI_data_for_DART/`: aridity = GRIDMET `pr` / `eto`; drought = `spei1y` from the
GRIDMET/DROUGHT collection; both annual means, extracted as Earth Engine zonal means per treatment
polygon into `Annual_Mean_{AI,SPEI}_For_DART_1km.csv` (1980-2020), extended 2021-2024 by
`AI_SPEI_data_for_DART.py` and stitched by `combine_outputs.R`. `make_shp_chunks.R` needs `sf`, which
is not installed; its outputs already exist.

**Not runnable from BEM's machines.** `params_conus_MASTER.R` / `Run_dart_conus_MASTER.R` point at
`/90daydata/aeroldc/DART_MASTER/` on the ARS cluster (27 CONUS covariate rasters plus the ROI
shapefile); `create_trt_masks_DART.R` at `D:/DART_rasters/` and a OneDrive path on GH's machine.
