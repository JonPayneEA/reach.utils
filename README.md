# reach.utils

Utility functions for the [reach](https://github.com/JonPayneEA) ecosystem.
Provides shared helpers for datetime handling, configuration loading, structured
logging, file paths, and project scaffolding, designed for use
in Environment Agency hydrological pipelines.

## Installation

```r
# install.packages("remotes")
remotes::install_github("JonPayneEA/reach.utils")
```

## Overview

| Module | Functions | Purpose |
|---|---|---|
| `datetime` | `as_utc`, `parse_datetime`, `floor_to`, `snap_to_datetime`, `seq_datetime`, `water_year`, `record_water_year`, `water_year_label`, `detect_gaps`, `is_complete_series`, `format_duration` | Parse, coerce, round, and validate datetime series |
| `config` | `load_config`, `merge_configs`, `get_config_val`, `config_val_as`, `expand_config_paths`, `validate_config`, `config_from_env` | Load and query YAML/JSON configuration files |
| `activities` | `register_activity`, `list_activities`, `run_pipeline` | Register package functions as named activities and run them from a pipeline YAML |
| `logging` | `log_info`, `log_warn`, `log_error`, `log_debug`, `log_section`, `log_timed`, `log_progress`, `log_to_file` | Timestamped structured console and file logging |
| `path` | `ensure_dir`, `check_file_exists`, `resolve_path`, `find_latest_file`, `swap_ext` | File path utilities |
| `templates` | `create_project`, `create_config`, `create_script`, `create_script_template`, `create_readme`, `create_report`, `create_function` | Project scaffolding and file templates |
| `assert` | `assert_posixct`, `assert_numeric`, `assert_scalar`, `assert_length`, `assert_same_length`, `assert_choice` | Pipeline argument guards with informative errors |
| `epoch` | `water_year_bounds`, `water_year_seq`, `split_water_years`, `complete_water_years`, `label_season` | Water-year calendars, splitting, and season labelling |
| `report` | `write_report`, `in_summary`, `read_plot_notes`, `report_heading`, `report_text`, `report_list`, `report_code`, `report_table`, `report_alert`, `report_figure`, `report_image`, `report_note`, `report_prompt`, `write_word`, `has_pandoc` | Reports built from blocks: one self-contained HTML file with a Markdown copy, or a Word draft to edit (through pandoc) |
| `catchment_modules` | `catchment_status`, `module_record`, `module_handoff`, `module_finish`, `module_catchment`, `module_file`, `settings_for_yaml` | What each step of a catchment's work leaves in its folder, and what has been run or is out of date |
| `rating_handoff`, `rating_follow_up` | `read_rating_handoff`, `record_summary`, `rating_follow_up` | What the rating review hands on, read the same way by the rain comparison and the calibration, and whether the rating needs more work |
| `series_classes` | `FlodeRainfall_`, `FlodeFlow_`, `FlodeLevel_` (`Daily`, `15min`), `FlodePotEvap_` (`Daily`, `Hourly`, `15min`), `FlodeSeries`, `hydro_series`, `series_class`, `series_step_minutes`, `as_data_table`, `as_long`, `disagg_to_15min`, `as_date_string` | The classes every package holds a series in |
| `series` | `read_hydro_series`, `align_series`, `convert_units`, `fill_gaps`, `zero_negatives`, `preparation_notes` | Read hydrometric series, put them on one time step in the models' units and fill gaps, with a note of each step |
| `flat_yaml` | `read_flat_yaml` | Read a settings file whose groups are only headings, naming any key it does not know |
| `set_yaml_setting` | `set_yaml_setting` | Change one setting in a YAML file by name, leaving its other lines and comments alone |
| `seed` | `with_seed` | Run code under a fixed random seed, then put the caller's random state back |

Quality control of time series lives in
[reach.io](https://github.com/JonPayneEA/reach.io).

## Usage

### Datetime

```r
library(reach.utils)

# Coerce to UTC POSIXct
as_utc("2024-01-15 09:30:00")

# Floor a series to 15-minute intervals
floor_to(x, "15 minutes")

# Detect gaps in a regular series
detect_gaps(timestamps, step = "15 minutes")

# Check a series is complete with no missing steps
is_complete_series(timestamps, step = "15 minutes")

# Format an elapsed time readably
format_duration(3723)  # "1h 2m 3s"
```

### Configuration

```r
# Load a YAML config file
cfg <- load_config("config/pipeline.yml")

# Retrieve a nested value with type coercion
to_file <- config_val_as(cfg, c("logging", "to_file"), "logical")

# Merge a base config with environment-specific overrides
cfg <- merge_configs(load_config("config/base.yml"), load_config("config/prod.yml"))

# Override config values from environment variables
# e.g. REACH__LOGGING__LEVEL=debug maps to cfg$logging$level
cfg <- merge_configs(cfg, config_from_env("REACH"))
```

### Pipeline activities

Any reach package can register its functions as named activities in its own
`.onLoad()`, so a single YAML config can chain steps across packages:

```r
# Inside reach.io's .onLoad(libname, pkgname):
reach.utils::register_activity("backfill",    run_backfill,    package = pkgname)
reach.utils::register_activity("incremental", run_incremental, package = pkgname)
```

```yaml
# pipeline.yml
global:
  registry_path: data/fw_bronze/gauge_registry/gauge_registry.parquet
  output_dir: data/fw_bronze/flow

activities:
  - name: backfill
    package: reach.io
    args:
      start_date: "2000-01-01"
      end_date: "2024-12-31"
  - name: incremental
    package: reach.io
```

```r
# Run it. Any activity argument left unset above is filled in from `global`
# when the target function has a matching parameter name
reach.utils::run_pipeline("pipeline.yml")

# Or from a shell/cron entry:
# Rscript -e 'reach.utils::run_pipeline("pipeline.yml")'
```

The run stops immediately if an activity is unregistered, its package isn't
installed, or the activity itself errors.

### Logging

```r
log_info("Pipeline started for site {.val {site_id}}")
log_warn("Missing values detected: {n} gaps found")
log_error("Input file not found: {.path {path}}")

# Time a block of code
log_timed("Data import", {
  df <- read.csv("data/observations.csv")
})

# Progress through a loop
for (i in seq_along(sites)) {
  log_progress(i, length(sites))
}

# Mirror output to a file
log_to_file("logs/run.log")
```

### Paths

```r
# Create a directory if it doesn't exist
ensure_dir("outputs/plots")

# Abort with a clear error if a file is missing
check_file_exists("data/observations.csv")

# Find the most recently modified CSV in a folder
find_latest_file("outputs/", "*.csv")

# Swap a file extension
swap_ext("data/flow.csv", "parquet")  # "data/flow.parquet"
```

### Reports

```r
# One HTML file with every figure embedded, and a Markdown copy beside it
write_report(
  list(
    report_heading("Flow check", 1),
    in_summary(report_alert("Two gaps found", ok = FALSE)),
    report_table(data.frame(start = "2024-01-01", hours = 3), "The gaps"),
    report_figure("flow", function() plot(1:10), "Flow")
  ),
  folder = "outputs/flow-check", title = "Flow check", summary = "summary.md"
)
```

### Templates

```r
# Scaffold a full project directory in one call
create_project(author = "Forecasting and Warning Team")
# Creates: R/, data/raw/, data/processed/, config/, outputs/, logs/,
#          tests/testthat/, .gitignore, config/pipeline.yml

# Create a starter YAML config (also called automatically by create_project)
create_config(site_id = "42001")

# Create a new R script pre-filled with the reach.io header
create_script(
  file_name = "data_import",
  file_path = "R",
  author    = "Forecasting and Warning Team",
  email     = "forecasting@environment-agency.gov.uk"
)

# Create a new function stub with a Roxygen2 skeleton
create_function(
  "aggregate_flow",
  parameters = c("x", "values", "by")
)

# Set the RStudio new-script template to the reach.io standard header
create_script_template()

# Create a README.qmd skeleton
create_readme(
  format       = "github",
  author       = "Forecasting and Warning Team",
  readme_title = "My Reach Project"
)

# Create a formal analytical report template
create_report(
  format       = "html",
  file_name    = "flood_analysis_2024",
  report_title = "Flood Frequency Analysis: River Avon at Evesham",
  author       = "Forecasting and Warning Team"
)
```

### Assertions

```r
# Guard a function entry point
assert_posixct(timestamps)
assert_numeric(values, allow_na = FALSE)
assert_scalar(threshold)
assert_same_length(timestamps, values, args = c("timestamps", "values"))
assert_choice(method, c("linear", "locf", "constant"))
```

### Epoch (water-year calendar)

```r
# Get the start/end instants of a water year
water_year_bounds(2023)
# $start  2023-10-01 09:00:00 UTC
# $end    2024-10-01 08:59:59 UTC

# Start datetimes for a range of water years
water_year_seq(2020, 2024)

# Split a series into per-water-year subsets
chunks <- split_water_years(timestamps, values)

# Which water years have complete 15-min coverage?
complete_water_years(timestamps, by = "15 mins")

# Assign EA quarter labels (Q1 Oct-Dec, Q2 Jan-Mar, Q3 Apr-Jun, Q4 Jul-Sep)
label_season(timestamps, scheme = "ea_quarter")

# Or meteorological / hydrological (wet/dry) seasons
label_season(timestamps, scheme = "meteorological")
label_season(timestamps, scheme = "hydrological")
```

## Dependencies

**Required:** `cli` (>= 3.6.0), `data.table` (>= 1.15.0), `jsonlite`, `lubridate`, `yaml`

**Optional:** `quarto` (for `create_readme` rendering)

## License

MIT. See [LICENSE](LICENSE).
