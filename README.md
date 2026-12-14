# fwi25-tools
A set of tools being developed to support the use of the FWI2025 release

## FWI Calculator 
This is an R Shiny app that can be used to input an hourly weather file and calculate FWI2025 outputs, view FWI2025 outputs as tables, download the tabular data, visualize the data with interactive plots and download the plots. It currently functions only on a pre-made hourly file. The user can set all constraints as required. The app also lets you compare the FWI25 to FWI87 for overlapping variables. 
Currently works utilizing the `main` branch from the https://github.com/nrcan-cfs-fire/cffdrs-ng repo ,and uses the FWI87 code from the cffdrs r package package

Hourly CSV inputs can use a single Date-Time column (including `Date (UTC)`),
separate Date and Time columns, or Year/Month/Day/Hour fields. ISO 8601
timestamps such as `2026-05-01T07:00:00Z` are supported without splitting the
column. `Z` and numeric offsets identify absolute instants, which are converted
to the selected input time zone; timestamps without an offset are interpreted
in that time zone. Check the column mappings after uploading. Files without
latitude/longitude columns require manual coordinates.

### GitHub Pages deployment

The [deployment workflow](.github/workflows/deploy.yml) exports the app with
Shinylive on pushes to `main` or via **Run workflow** in GitHub Actions.
It caches installed R dependencies using `setup-r-dependencies` and caches
Shinylive's downloaded asset bundle separately. The dependency cache is keyed
by the runner OS, R version, architecture, and resolved package dependencies;
the asset cache is keyed by the runner OS, architecture, and Shinylive package
version. The app is exported afresh on every run.

The build disables automatic `renv` activation so installation and export use
the same action-managed R library. Local `renv` behavior is unchanged.
Deployment dependencies are listed explicitly in the workflow; this build does
not restore `renv.lock`. Add new app packages to that list when needed.
Only required package dependencies are installed, excluding optional
`Suggests` packages. The first run (or a cache miss after dependency/R updates)
will still need to install packages and download assets. R setup runs on each
build and is not covered by these caches.

### Input integration tests

From the repository root, run:

```r
source("test/test_input_files.R")
source("test/test_csv_datetime.R")
```

The input suite exercises every CSV/TXT fixture in `test_inputs` through the
Shiny upload, automatic mapping, preparation, and FWI25 engine modules. It checks
preservation of observed weather, hourly continuity, finite indices, agreement
with the vendored model after display rounding, and identical results for
equivalent PRF variants (including each station in the multi-station fixture).

Test settings are FFMC/DMC/DC = 85/6/15, no start-date filter, and fixed UTC-6
for JAWO/Razorback or UTC-5 for the other fixtures. Coordinate-free PRF variants
use the original PRF coordinates; Razorback uses test-only defaults of 55/-120.
Use actual coordinates and appropriate starting codes for operational results.

Special cases:
- `JAWO wx.csv` requires accepting gap filling: 496 observations become 552
  hourly rows, including synthesized hours at the partial-day boundaries.
- `apk-1700s-hrly.csv` contains 87 daily observations at a fixed hour, not a
  continuous hourly stream. The app converts these to 2,088 hourly estimates.
- The comma-separated `.txt` fixture is tested through the upload parser;
  browser file-picker filtering is not covered.

These are module integration tests, not browser tests or independent scientific
validation of FWI2025. Optional grass inputs such as `gfl`/`pc` in the TRA
fixture are not mapped by the app; grass calculations use model defaults.

Set folder structure:
your-project/
├─ app.R                  # (paste the Shiny app below)
└─ ng/
   ├─ NG_FWI.r
   ├─ make_inputs.r
   ├─ util.r
   └─ data/               # optional; copy from the repo if needed
      └─ wx_prf.csv       # example resource used by repo functions

