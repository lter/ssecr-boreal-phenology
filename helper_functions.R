# ==============================================================================
# SSECR Arctic-Boreal synthesis group
# Author of this script:
# Aim of this script: Shared settings and helper functions, sourced at the top
#                     of every numbered pipeline script
# AI use: For this script, the author used the claude.ai chat interface
#         (Model Claude Opus 5.5) to create / improve their code
# ==============================================================================
#
# This file is not run on its own. Every pipeline script starts with
#   source("helper_functions.R")
# so that folder names and small helpers are defined in one place only.
# ------------------------------------------------------------------------------


# Folder paths -----------------------------------------------------------------
# All paths are relative to the project root (the folder that holds the .Rproj),
# so the scripts work on every computer without absolute paths. Open the .Rproj
# in RStudio before running a script so the working directory is the project root.

paths <- list(
  raw          = file.path("00_output", "00_raw_data"),
  raw_qa       = file.path("00_output", "00_qa"),

  flux_out     = file.path("01_output", "01_processed_fluxnet_data"),
  flux_fig     = file.path("01_output", "01_figures"),
  flux_qa      = file.path("01_output", "01_qa"),

  nonflux_out  = file.path("02_output", "02_processed_nonfluxnet_data"),
  nonflux_fig  = file.path("02_output", "02_figures"),
  nonflux_qa   = file.path("02_output", "02_qa"),

  joined_out   = file.path("03_output", "03_joined_flux_data"),
  joined_fig   = file.path("03_output", "03_figures"),
  joined_qa    = file.path("03_output", "03_qa")
)


# Create folders ---------------------------------------------------------------
# Creates one or more folders (and any missing parent folders) if needed.
make_dirs <- function(...) {
  dirs <- c(...)
  for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  invisible(dirs)
}


# Read a FLUXNET-style csv -----------------------------------------------------
# Missing values in FLUXNET files are coded as -9999, so they become NA here.
# check.names = FALSE keeps the column names exactly as in the file.
# Extra arguments go to read.csv().
read_flux_csv <- function(path, ...) {
  read.csv(
    path,
    na.strings       = c("", "NA", "-9999", "-9999.0", "-9999.00"),
    check.names      = FALSE,
    stringsAsFactors = FALSE,
    ...
  )
}



# Site ID and network from a FLUXNET file name ---------------------------------
# e.g. ICOS_FI-Var_FLUXNET_FLUXMET_DD_2016-2025_v1.3_r1.csv -> "FI-Var", "ICOS"
#      AMF_CA-ARB_FLUXNET_FLUXMET_DD_2011-2024_v1.3_r1.csv  -> "CA-ARB", "AMF"
site_from_filename <- function(file_name) {
  stringr::str_match(basename(file_name), "^[A-Za-z0-9]+_([A-Za-z0-9]{2}-[A-Za-z0-9]{3})_")[, 2]
}

network_from_filename <- function(file_name) {
  stringr::str_extract(basename(file_name), "^[A-Za-z0-9]+")
}


# FLUXNET TIMESTAMP (YYYYMMDD number) to Date ----------------------------------
fluxnet_date <- function(x) {
  as.Date(as.character(x), format = "%Y%m%d")
}


# Soil temperature depth bins --------------------------------------------------
# DECISION: placeholder bins in cm. Look at 01_output/01_figures/
# probe_depth_distribution.png and 01_output/01_qa/probe_depth_counts.csv first, then
# set the bins here (or keep exact depths only). Used in 01b and 03a.
depth_breaks_cm <- c(0, 5, 15, 30, 60, Inf)
depth_labels    <- c("0-5 cm", "5-15 cm", "15-30 cm", "30-60 cm", ">60 cm")

add_depth_bin <- function(data) {
  dplyr::mutate(
    data,
    depth_bin = cut(depth_cm, breaks = depth_breaks_cm, labels = depth_labels,
                    right = FALSE, include.lowest = TRUE)
  )
}


# Half-hourly / hourly to daily ------------------------------------------------
# Used for non-FLUXNET data (02 scripts). Returns one row per site and day with
# the daily mean of each variable plus a <variable>_coverage column (share of
# time steps with data). Days below min_coverage get NA.
#
# `data` needs columns site_id and timestamp_start (POSIXct, local standard
# time, the same convention as FLUXNET). The day a value belongs to is taken
# from timestamp_start, so the 23:30-00:00 record stays on the right day.
#
# DECISION: min_coverage = 0.8 (at least 80% of half-hours present) is a
# placeholder. FLUXNET itself keeps gap-filled days, so we may want to match
# whatever rule we use for the FLUXNET QC columns.
#
# Note on units: fluxes in umol m-2 s-1 averaged over a day can be converted to
# g C m-2 d-1 by multiplying with 12.011e-6 * 86400 (= 1.0378) so they match
# FLUXNET daily units. Do this in the source script after aggregation.
aggregate_to_daily <- function(data, vars, steps_per_day = 48, min_coverage = 0.8) {
  data |>
    dplyr::mutate(date = as.Date(timestamp_start)) |>
    dplyr::select(site_id, date, dplyr::all_of(vars)) |>
    tidyr::pivot_longer(dplyr::all_of(vars), names_to = "variable", values_to = "value") |>
    dplyr::group_by(site_id, date, variable) |>
    dplyr::summarise(
      coverage = sum(!is.na(value)) / steps_per_day,
      value    = mean(value, na.rm = TRUE),
      .groups  = "drop"
    ) |>
    dplyr::mutate(value = dplyr::if_else(coverage >= min_coverage, value, NA_real_)) |>
    tidyr::pivot_wider(
      names_from  = variable,
      values_from = c(value, coverage),
      names_glue  = "{variable}__{.value}"
    ) |>
    dplyr::rename_with(~ stringr::str_remove(.x, "__value$")) |>
    dplyr::rename_with(~ stringr::str_replace(.x, "__coverage$", "_coverage"))
}


# Save and read large files ----------------------------------------------------
# qs2 files are much faster to save and load than .rds for large tables.
save_qs2 <- function(x, path) {
  qs2::qs_save(x, path)
  message("Saved: ", path)
  invisible(path)
}

read_qs2 <- function(path) {
  qs2::qs_read(path)
}


# Save a small QA table --------------------------------------------------------
write_qa <- function(x, path) {
  readr::write_csv(x, path)
  message("QA table written: ", path)
  invisible(path)
}
