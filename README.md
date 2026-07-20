# HFCA Voronoi Incidence Mapping Tool

Interactive, trainee-facing Shiny version of the SNT 2026 HFCA Voronoi incidence
pipeline. Upload a facility list, choose a geographic scope, run the
tessellation, preview the map, and download GIS/CSV/RDS/image outputs — without
writing R.

See [`PLAN_hfca-shiny-tool.md`](PLAN_hfca-shiny-tool.md) for the full design and
build phases. This is the source of truth.

## Status

**Phases 1–2 complete.**

Phase 1 (scaffold + core + tests):
- `R/voronoi.R` — tessellation core adapted from the batch pipeline
  (`02_data-preparation/hfca-incidence/00_scripts/02_voronoi-shapefiles.R`):
  `incidence_category()`, `zone_levels`/`zone_colours`, `create_voronoi()`,
  `nested_voronoi()`.
- **Geometry-pairing fix:** the batch `create_voronoi()` pairs `st_voronoi` cells
  to facilities by position, but `st_voronoi` reorders its output — so ~95% of the
  batch's polygons carry the wrong facility's attributes. This app assigns each
  cell to the generator point it contains (`st_nearest_feature`). Counts/zones/
  totals are unchanged (parity holds); geometry is now correct. The batch scripts
  and downstream outputs still need the same fix (tracked as a separate task).
- **min_dist fix:** the batch `nested_voronoi()` used a purrr `~` formula whose
  `...` dropped the caller's `min_dist` and passed the district index instead, so
  the batch's "min_dist = 0" actually merged facilities within `district_index`
  metres (~120 HFCAs over-merged → 2939 vs a true-0 count of 3059). The app uses
  an explicit closure so `min_dist` works. The batch scripts/outputs still need
  the same fix.
- `tests/testthat/` — unit tests for the core plus the **batch-parity gate**.
  Because the reference file carries both batch bugs, the gate now asserts the
  invariants (total pop/cases match; geometry correctly paired) rather than exact
  polygon-count/zone equality.

Phase 2 (bundled boundaries):
- `data-raw/prepare_boundaries.R` — offline prep that reads the authoritative
  `02_data-preparation/shapefiles/district-shp.rds`, simplifies it
  (topology-preserving, `rmapshaper::ms_simplify`), derives provinces by
  dissolving the simplified districts, and writes the bundled GeoPackages.
- `inst/extdata/zambia_districts.gpkg` (116 districts, ~0.8 MB) and
  `zambia_provinces.gpkg` (10 provinces, ~0.3 MB) — simplified from a 12 MB
  source; province borders are coincident with district edges.
- `R/load_boundaries.R` — reads the bundled layers and filters to a scope
  (whole country / by province / by district), with UI choice helpers.

Phase 3A (upload QA engine — Shiny-free logic):
- `R/admin_checks.R` — spatial/QA helpers lifted & adapted from `00_data-prep.R`:
  `normalize_admin_name()`, `find_connected_components()`, `geocode_facilities()`
  (single district join → spatial admin + mismatch flags),
  `snap_outside_admin_facilities()` (opt-in, parameterised snap distance, records
  `distance_moved_m`), `merge_exact_coordinate_facilities()` (sums cases + pop,
  unified merge-flag schema), `build_proximity_review()`.
- `R/validate_upload.R` — canonical schema (`province`/`district` canonical,
  `geo_*` demoted to synonyms), header auto-detect (exact/synonym/fuzzy via
  `stringdist`), `apply_mapping()` (coercion + mapping rules), coordinate sanity,
  and `run_upload_qa()` — the three-tier orchestrator (error / drop-by-default /
  opt-in snap / flag-only) returning the cleaned facility table plus
  cleaning-review, proximity, exact-merge reviews and a summary.

Phase 3B (Shiny upload module):
- `R/mod_upload.R` — `parse_upload()` (CSV/XLSX as character) and the Shiny module
  (`mod_upload_ui`/`mod_upload_server`): file upload, collapsible column-mapping
  widget (status + live preview), QA options with the **opt-in snap control (off
  by default)** and a prominent out-of-boundary warning, summary card, review DTs
  (cleaning / proximity / exact-merge), and CSV downloads. Returns a reactive
  with the `run_upload_qa()` result for later phases.
- `R/example_template.R` + `inst/extdata/example_facilities.csv` — synthetic
  template download (no real facility data).
- `app.R` now wires the module, sets `shiny.maxRequestSize = 30 MB`, and loads
  the bundled boundaries once at startup.

Negative `total_cases` is rejected (dropped with a reported count); zero is
retained.

Phase 4 (scope + tessellation + map preview):
- `R/tessellate.R` — `run_tessellation()` (QA→core adapter; renames
  `province`/`district` → `geo_*` for the verbatim core) and `annotate_merges()`
  (per-polygon merge flag: `n_facilities_merged`, max-case `retained_org_unit_uid`,
  `merged_org_unit_uids`, `merge_note`), plus `hfca_summary_table()`.
- `R/make_map.R` — `make_hfca_map()`, the batch ggplot recipe (zone colours,
  district + white/black province outlines, theme_void).
- `R/mod_scope.R` — country / province / district scope with multi-select.
- `R/mod_preview.R` — `min_dist` input, Run button (no auto-run), `withProgress`
  tessellation, map + per-HFCA summary DT; returns the `v_result` reactive.

Phase 5 (downloads):
- `R/make_exports.R` — output writers: `export_pipeline_rds()` (exact
  `voronoi_2025_complete.rds` schema, drop-in for the pipeline), `export_annotated_rds()`
  (adds the polygon merge audit), `export_geopackage()` / `export_shapefile_zip()`
  (flatten the `org_unit_uid` list-col to `org_unit_uids`), `export_summary_csv()`,
  `export_map()` (PNG/PDF via ggsave), and `scope_slug()` / `build_filename()`
  (`hfca_voronoi_<scope>_<YYYYMMDD>.<ext>`).
- `R/mod_downloads.R` — buttons for map, GeoPackage, zipped shapefile, pipeline
  RDS, annotated RDS, summary CSV, and a "Download all outputs (.zip)" bundle
  (incl. the QA review CSVs).

Audit tiers: facility-level snap audit (`snapped_inside_admin`,
`distance_moved_m`) is in the cleaning-review CSV; polygon-level merge audit is on
the GeoPackage, summary CSV, and annotated RDS; the pipeline RDS stays
schema-exact. Summary CSV columns are provisional pending the Excel HFCA ranking
tool's expected headers.

Phase 6 (partial — polish):
- **6A clipping toggle** — `run_tessellation(clip = "district" | "selection")`;
  `tessellate_to_selection()` tessellates all in-scope facilities together and
  clips to the selection's outer boundary (catchments may cross districts). Both
  modes use the corrected cell→point assignment.
- **6C UI pass** — `bslib` `page_sidebar` with a stepped accordion (Upload /
  Scope / Run) in the sidebar and cards/tabs (Upload review, Map, Downloads) in
  the main area. Module UIs split into controls vs. output halves.
- **6B optional boundary upload** — `R/mod_boundary.R`: a "Step 0 · Boundary
  source" control (Zambia bundled, default, or upload `.gpkg` / `.geojson` /
  zipped `.shp`) with a layer picker for multi-layer GeoPackages and an
  admin-name mapping (district required; province optional, defaults to district).
  `boundaries` is now a **reactive** threaded through the upload/scope/preview
  modules, so scope, QA geocoding, and tessellation work against any boundary.

Phase 7 (deploy prep — deploy itself is maintainer-run):
- Deploy-readiness audited: no `PATHtoolsZambia`/`retrieve()`/`rmapshaper` at
  runtime, no absolute paths, only synthetic example data bundled.
- **Performance:** a full-country run (~2,900 facilities, 116 districts) is **~6 s
  total and < ~100 MB peak** (QA ~0.7 s, district tessellation ~4.9 s, map < 0.5 s),
  so the smallest instance suffices and no async is needed.
- `deploy.R` (rsconnect; renv-ignored, excluded from the bundle) + `.rscignore`
  restrict the bundle to runtime files (app.R, R/, www/, inst/extdata/,
  renv.lock — ~1.5 MB + packages).

UI pass (2026-06-16): tabbed workflow (Data & quality → Map → Downloads) via
`bslib::page_navbar` with an NMEC-inspired green theme (chrome kept distinct from
the red incidence palette), Ministry of Health + PATH partner logos (`www/`),
and Google fonts (Barlow / Source Sans 3, bundled locally). The Map tab toggles
between a **static** report-style map and an **interactive leaflet** map (CartoDB
basemap, HFCA popups, toggleable facility-points layer); both legends always show
the full incidence palette. The Data & quality tab also has an interactive
facility-location preview map (coloured by QA status). Downloads live in a
collapsed "Downloads" accordion in the Map tab sidebar (gated until a run) — a
single output-type dropdown (incl. "All outputs (.zip)") plus one Download
button. Brand hex are a Zambian-national stand-in — swap the `nmec_*` values at
the top of `app.R` once the official palette is confirmed. See `design/` for
screenshots + notes (excluded from the deployed bundle).

Access to care (Tab 3, 2026-06-16): % of population within a walking-time
threshold (default 60 min) of an uploaded facility, population-weighted, by
district. Uses the public `traveltime` package (MAP 2020 walking friction) + a
1 km GRID3 population grid, both bundled (`inst/extdata/zambia_friction_walk.tif`,
`zambia_pop_1km.tif`; prepped by `data-raw/prepare_access_layers.R`). Compute is
**province-tiled** (whole-country loops the provinces, keeping `gdistance`
bounded). `R/access_to_care.R` (engine) + `R/mod_access.R` (tab). Outputs a
per-district CSV and a choropleth (PNG). Adds runtime deps `traveltime`
(idem-lab, GitHub), `gdistance`, `malariaAtlas`, `terra`; deploy bundle ~7.6 MB.

Later: final deploy to staging (needs maintainer credentials), further UI visual
polish (empty states, mapping widget), confirmed branding/theme, optional
user-uploaded population layer for the access tab.

## Deployment

The app deploys to shinyapps.io. Deployment is run by a maintainer with their own
account credentials (see `deploy.R` in this folder):

```sh
# one-time: install.packages("rsconnect"); rsconnect::setAccountInfo(name, token, secret)
Rscript deploy.R
```

`deploy.R` lists the exact files to bundle (app.R, R/, www/, inst/extdata/,
renv.lock) and pre-checks they exist. Everything else (data-raw/, tests/,
design/, the renv library, deploy.R itself) is excluded via `.rscignore`.
`rsconnect` is a deploy-only tool and is excluded from the runtime dependency set.
Run it with the project's renv active so the pinned package versions are deployed.

## Project layout

```
app.R                     # Shiny entry point (upload module wired in)
R/voronoi.R               # lifted tessellation core (Shiny-free, namespaced)
R/load_boundaries.R       # read bundled boundaries + scope filtering
R/admin_checks.R          # spatial/admin QA helpers (lifted from 00_data-prep.R)
R/validate_upload.R       # column mapping + three-tier QA orchestrator
R/example_template.R      # synthetic example template
R/mod_upload.R            # Shiny upload/mapping/QA module
R/tessellate.R            # QA->core adapter + per-polygon merge annotation
R/make_map.R              # HFCA incidence map (batch ggplot recipe)
R/mod_scope.R             # scope selection module
R/mod_preview.R           # run + map/summary preview module
R/make_exports.R          # output writers (rds/gpkg/shp/csv/map)
R/mod_downloads.R         # downloads module
R/mod_boundary.R          # boundary source: bundled or user upload
inst/extdata/             # bundled boundary gpkgs + example_facilities.csv
data-raw/prepare_boundaries.R   # offline boundary prep (reads saved snapshot)
tests/testthat/           # unit tests + batch-parity test
renv.lock, renv/          # pinned dependencies
```

## Running the tests

From this folder:

```sh
Rscript -e 'testthat::test_dir("tests/testthat")'
```

- The **unit tests** run anywhere `sf`/`dplyr`/`testthat` are installed.
- The **batch-parity test** rebuilds the 2025 incidence table and tessellates it
  against the full-resolution district shapefile via
  `PATHtoolsZambia::retrieve("district-shp")`, comparing polygon count, zone
  distribution, total catchment pop, and total cases against
  `voronoi_2025_complete.rds`. It **runs locally** (where `PATHtoolsZambia` and
  the data fixtures exist) and **skips cleanly** elsewhere, so `retrieve()` never
  enters the deployed runtime path.

## Dependencies

Managed with `renv` (`renv.lock`). Restore with:

```sh
Rscript -e 'renv::restore()'
```

Notes:
- `rmapshaper` is a **prep-only** dependency (used by
  `data-raw/prepare_boundaries.R` to simplify boundaries); it is not loaded at
  app runtime.
- `PATHtoolsZambia` is **not** a dependency of this app. Its `retrieve()` is
  defunct under `pins >= 1.4`; both the boundary prep and the parity test read
  saved on-disk snapshots instead, so nothing in the app or tests calls it.
