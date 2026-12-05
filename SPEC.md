# Guatemala Sampling Locality Manager — Shiny App Specification

## 1. Goal

Build a clean, modular R Shiny web application to interactively explore,
select, deselect, and prioritize sampling localities across Guatemala in
environmental space (PC1 vs. PC2) and geographic space (interactive map),
and persist the updated selection to a Google Sheet.

## 2. Tech Stack & Coding Standards

- **Allowed R packages:** `shiny`, `ggplot2`, `leaflet`, `googlesheets4`.
  Use base R for all data manipulation; do not add other packages (no
  `tidyverse`, `dplyr`, `sf`, `terra`, `plotly`, `DT`, or `sortable`).
- **Code style:** Keep all R code lines <= 80 characters. Organize helper
  functions cleanly under `R/` and keep `app.R` concise.
- **Security:** Never hardcode credentials or Sheet IDs. Read them from
  environment variables (`GSHEETS_SHEET_ID`, `GSHEETS_KEY_PATH`, and
  optional `GSHEETS_JSON_CONTENT` for cloud deployment).

## 3. Data Schema

Both datasets share the exact same 14 columns:
`Longitude`, `Latitude`, `bio_1`, `bio_5`, `bio_6`, `bio_7`, `bio_12`,
`bio_13`, `bio_14`, `bio_15`, `PC1`, `PC2`, `Block`, `site_id`

- **Accessible points (static, bundled in app):**
  `data/accessible_points_subsampled.csv` (~2,000 rows, stratified by
  `Block`, guaranteed to include all initial selected sites).
- **Selected sites (dynamic, ~100 rows):**
  - Local fallback / Phase 1 testing: `data/selected_sites_initial_id.csv`
  - Production (Phase 3): Google Sheet identified by `GSHEETS_SHEET_ID`.
- **Matching rule:** Always match points between the accessible pool and
  the selected set using `site_id` (never floating-point coordinates).

## 4. UI Layout & Core Features

Use a clean `fluidPage` (or `navbarPage`) layout with:

1. **Top control bar / sidebar:**
   - Numeric input: **Priority / Sampled rows (first N)**, default `5`,
     min `0`, max `nrow(selected)`.
   - Slider input: **Accessible points alpha**, min `0.05`, max `1.0`,
     default `0.4`, step `0.05`.
   - Checkbox: **Show all accessible points on map** (default `FALSE`).
   - Status indicator showing current selected count (e.g., `Selected: 100`).
   - Action button: **Save to Google Sheets** (with confirmation modal).
   - Download button: **Download CSV** (exports current selected table).

2. **Main workspace (two side-by-side panels):**
   - **Left panel — Environmental Space (`ggplot2` PC1 vs. PC2):**
     - Plot all accessible points in light gray using the `alpha` value
       from the slider input.
     - Overlay selected points colored by group:
       - Rows `1:N` (Priority / Sampled): distinct color (e.g., `#D95F02`)
         and slightly larger point size.
       - Rows `(N+1):nrow` (Planned): distinct color (e.g., `#1B9E77`).
     - **Zooming:** Drag a brush box and **double-click** to zoom into the
       brushed PC1/PC2 range; **double-click** without a brush to reset zoom.
     - **Selection/Deselection:** **Single-click** near a point
       (`nearPoints()`) to toggle it:
       - If unselected -> append its row from `accessible_points` to the
         bottom of the selected data frame.
       - If selected and row index `> N` -> remove it from the selected
         data frame.
       - If selected and row index `<= N` -> **locked**; do not remove and
         show a brief `showNotification()` explaining it is a locked
         priority/sampled site.
     - Small info text below the plot displaying `site_id`, `Block`,
       `Longitude`, `Latitude`, `bio_1`, and `bio_12` for the last clicked
       or hovered point.
   - **Right panel — Geographic Space (`leaflet`):**
     - Initialize once with `leafletOptions(preferCanvas = TRUE)` and free
       basemaps (`CartoDB.Positron`, `OpenStreetMap`, `Esri.WorldImagery`)
       with `addLayersControl()`.
     - Use `leafletProxy()` to update markers when selections or `N` change
       without resetting the user's current map zoom/pan.
     - Color selected markers identically to the PC plot, with popups
       showing `site_id`, row number, status (`Priority/Sampled` vs.
       `Planned`), `Block`, and coordinates.
     - Toggleable layer for the ~2,000 accessible points (small gray circle
       markers) controlled by the checkbox.

3. **Bottom panel — Selected Sites Table & Promotion:**
   - **Promote to Sampled / Priority control:** Include a `selectInput`
     listing currently planned `site_id`s (rows `(N+1):nrow`) paired with
     an action button **"Mark as Sampled (Move Up)"**. Clicking the button
     moves that row to position `N + 1` in the selected data frame and
     automatically increments `N` by `1` so the site immediately becomes
     Priority / Sampled and locked.
   - Render the current selected sites data frame (showing row index,
     `site_id`, status, `Block`, `Longitude`, `Latitude`, `PC1`, `PC2`) so
     the user can verify the exact order before saving.

## 5. Google Sheets Persistence (Phase 3)

- Authenticate on startup using `googlesheets4::gs4_auth()`:
  - If `GSHEETS_JSON_CONTENT` env var is set (for deployed server), write
    it to a temp file and authenticate from that path.
  - Otherwise, authenticate using `GSHEETS_KEY_PATH`.
- Load the selected sites from `GSHEETS_SHEET_ID` on app startup (fall
  back to `data/selected_sites_initial_id.csv` with a warning notification
  if credentials are not set).
- Clicking **Save to Google Sheets** opens a `modalDialog()` showing how
  many sites will be written. On confirmation, overwrite the sheet with
  `googlesheets4::sheet_write(data, ss = sheet_id, sheet = 1)` and show a
  success/error notification.

## 6. Phased Implementation Plan

Build and verify in three sequential phases. Pause after each phase so I
can test with `shiny::runApp()`.

- **Phase 1:** Project scaffolding, load local CSVs, render linked PC1–PC2
  `ggplot2` plot (with brush + double-click zoom) and `leaflet` map (with
  selected points and toggleable accessible points).
- **Phase 2:** Add single-click toggle selection/deselection, accessible
  points alpha slider, first-N priority coloring and locking, hover/click
  info readout, "Mark as Sampled (Move Up)" promotion control, selected
  sites table, and CSV download button.
- **Phase 3:** Integrate `googlesheets4` read-on-startup and
  Save-to-Google-Sheets with confirmation modal using `.Renviron`
  variables.
  