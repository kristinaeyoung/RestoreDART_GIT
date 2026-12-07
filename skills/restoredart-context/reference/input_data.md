# RestoreDART input file: full profile and metadata workbook

Read before describing the input CSV in prose or metadata, before claiming anything about missing
values, the coordinate system or the study-area extent, or before touching the metadata workbook.
Profiled in full (every row, not a sample) on 7 October 2026 against
`1_combined_filter_input_data_06192026.csv`, which is byte-identical to the live `10072026` file.

## Shape, key and verified relations

- 9,094,508 rows x 30 columns. **Row key is (`polygon`, `pixel`, `fun_group`, `year_RAP`).**
- 860 polygons (ids 2-1541, non-consecutive). `pixel` **restarts at 1 in every polygon**, so a
  location is the pair (`polygon`, `pixel`): 61,311 pairs, median 36 pixels per polygon, 60,102
  unique X/Y.
- Verified in every row: `year_diff == year_RAP - year_tx`; `sig == (lower > 0 | upper < 0)`;
  `tx_coarse` is exactly the four boolean component flags concatenated alphabetically with `;`;
  `mean_cover_5YBT` is constant within (`polygon`, `pixel`, `fun_group`); `objective` is constant
  within `polygon` (0 of 860 vary). `sig` is TRUE in 10.17% of all rows.
- `fun_group` rows split near-evenly, 2.24-2.31 M each.

## Column semantics the names do not convey

- `effect`, `lower`, `upper` are in **percentage points of absolute RAP cover**.
- `fun_group`: AFG / PFG / SHR / TRE = annual forbs and grasses, perennial forbs and grasses,
  shrubs, trees. No `BAR` rows.
- `mean_cover_5YBT` = mean cover over the **5 Years Before Treatment** (precedent: Monroe et al.
  2020, see `manuscript.md`).
- Covariates: `aridity`, `spei`, `ELEVm` (973-3053 m), `SLOPE`, `MELTON`, `soilec`, `sand`, `silt`
  — **`clay` is absent**. `aridity` and `spei` are polygon-level means (see `dart_stage.md`).

## Categorical domains, counted over all rows

- 28 EPA Level IV ecoregions; `us_l4code` is 1:1 with `us_l4name`; they span Level III 13 (Central
  Basin and Range), 14 (Mojave Basin and Range), 18 (Wyoming Basin), 19 (Wasatch and Uinta
  Mountains), 20 (Colorado Plateaus), 21 (Southern Rockies) and 80 (Northern Basin and Range).
- `objective`: comma-separated, 41 observed combinations of 8 terms. `decrease_tre` is the most
  common term (5.87 M rows), `increase_tre` the rarest (70,262).
- `tx_coarse`: semicolon-separated, 14 combinations of the 4 components.
- `tx_fine`: semicolon-separated, 137 combinations of 17 component terms. The underscore is
  ambiguous — sometimes it qualifies a method (`soil disturbance_mechanical`), sometimes it joins a
  second action (`ground seeding_aerial seeding`).

## Missing values: none empty, but explicit missing-data codes

There are **no empty or NA cells**, but an unqualified "no missing values" claim is misleading:
`tx_fine` carries `na` (22,152 rows), `unknown` (174,841), `aerial seeding_unknown` (18,720) and
`ground seeding_unknown` (10,452). Whether these are treated as missing in analysis is an open item.

## Coordinates and study-area extent

The CRS is **not recorded in the file**. The X/Y values are consistent with CONUS Albers Equal Area
(EPSG:5070), under which pixels span 114.09-108.92 W and 37.01-42.21 N. That is corroboration, not
confirmation (method: transform the coordinate extremes with `pyproj` under the candidate CRS and
compare with the known study area), so the CRS stays an open item. Under it, **164 of the 60,102
unique locations, in 8 polygons, lie east of the Utah-Colorado line (109.045 W)** — 137 in Semiarid
Benchlands and Canyonlands, 27 in Monticello-Cortez Uplands. This is the data's answer to manuscript
open question 1: overwhelmingly Utah, with a small Colorado-side remnant.

## The metadata workbook

`1_combined_filter_input_data_06192026_metadata.xlsx`, built 7 October 2026 from
`metadata_attribute_template.xlsx` (single sheet `Attribute Metadata`: Dataset Name | Attribute
Label/Columns | Datatype | Units/Domain | Min | Max | Attribute Definition, written in the voice
"This attribute (x) is ..."). It survives at `RestoreDART/metadata/` (copy also in
`results/meeting_deliverables_07102026/`); `claude_visible/`, where it was first written, is gone. Three sheets:

- `Attribute Metadata` — the template's seven columns, one row per CSV column in file order, minima
  and maxima from all 9,094,508 rows.
- `Column Metadata` — 281 rows, one per observed value of the six categorical attributes, with
  record count and share. Delimited columns list component terms first, labelled
  `<attribute> (component term)`, then the observed combinations. Component counts are rows
  *containing* the term, so they sum past the total and their shares exceed 100%. The check that
  must hold: every non-component attribute's counts sum to exactly 9,094,508.
- `Dataset Notes` — file-level facts plus nine numbered OPEN ITEMS for BEM.

**BEM's datatype vocabulary (stated 7 Oct 2026):** `categorical` = a fixed, enumerable set of values
that can each be defined (values go on `Column Metadata`); `text` = free-form strings only. All six
string columns (`us_l4name`, `us_l4code`, `fun_group`, `objective`, `tx_fine`, `tx_coarse`) are
categorical; final tally 10 integer, 9 numeric, 6 categorical, 5 logical.

The open items — things the file does not record and BEM must supply before circulation:

1. `MELTON` definition and units (range 0-1981 is not the dimensionless Melton ruggedness number).
2. `SLOPE` units (0-79 admits degrees or percent).
3. Aridity-index source and formulation (0.09-12.17) — since answered by `DART Data and Methods.docx`.
4. `spei` accumulation window and source — since answered (`spei1y`, GRIDMET/DROUGHT).
5. Soil depth interval for `soilec`/`sand`/`silt` (`params_conus_MASTER.R` says 0-30 cm, but it is
   the template).
6. Nominal level and type of the `lower`/`upper` interval — since answered (95%, CausalImpact
   default), pending the missing RestoreDART params file.
7. Confirmation of the X/Y CRS.
8. `null_afg` (438,843 rows), documented as a plain reading: "no directional objective for annual
   forb and grass cover".
9. The `tx_fine` underscore, and whether `na`/`unknown` are missing-data codes.

The general procedure is the `make-metadata-file-usgs` skill (its `kernel.py` was smoke-tested on
this CSV and reproduces the datatype tally). Use `openpyxl` from Python: R's `openxlsx`/`writexl`
are not installed. Expect a LibreOffice `.~lock` file beside the workbook and do not write to a
workbook that has one.

## Reading the CSV from Python

The `python` environment has `pyproj` but no `pyarrow`. pandas chunked reads take ~30 s per pass at
~1.4 GB RSS; loading nine columns at once peaks ~8.5 GB.
