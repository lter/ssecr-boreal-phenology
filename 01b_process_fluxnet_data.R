# ==============================================================================
# SSECR Arctic-Boreal synthesis group
# Author of this script:
# Aim of this script: Read the daily FLUXNET (FLUXMET_DD) data of all sites,
#                     attach the soil temperature probe depths, and visualise
#                     soil temperature records for all available sites over
#                     their respective measurement period
# AI use: For this script, the author used the claude.ai chat interface
#         (Model Claude Opus 5.5) to create / improve their code
# ==============================================================================
#
# Input:  00_output/00_raw_data/**/*FLUXNET_FLUXMET_DD_*.csv
#         01_output/01_processed_fluxnet_data/fluxnet_probe_depths.csv   (from 01a)
# Output: 01_output/01_processed_fluxnet_data/fluxnet_daily.qs2
#           all sites stacked, all variables, one row per site and day (wide)
#         01_output/01_processed_fluxnet_data/fluxnet_ts_long.qs2
#           soil temperature only, one row per site, day and probe, with depth
#         01_output/01_qa/fluxnet_site_overview.csv
#         01_output/01_qa/fluxnet_site_variables.csv  (days with data per site and variable)
#         01_output/01_figures/ts_availability_heatmap.png
#
# Why a separate long soil temperature table instead of renaming the columns to
# include the depth (e.g. TS_F_MDS_1 -> TS_5cm)? Probe depths differ between
# sites and can change over time at one site, so a column name cannot hold the
# depth reliably. In the long table depth is simply a column, and binning is
# one extra column (depth_bin).
#
# IMPORTANT NOTE! Please don't forget to "GIT PULL" before you start working
# ------------------------------------------------------------------------------

library(tidyverse)
library(qs2)

source("helper_functions.R")

make_dirs(paths$flux_out, paths$flux_fig, paths$flux_qa)


# Settings ---------------------------------------------------------------------

# Only the daily files ("_DD_"), remove the FluxNET download meta data file
keep_pattern <- "FLUXNET_FLUXMET_DD_.*\\.csv$"

# The depth bins are set in helper_functions.R (add_depth_bin), so
# FLUXNET and non-FLUXNET data are binned the same way.


# Find the daily files ---------------------------------------------------------

csv_paths <- list.files(paths$raw, pattern = keep_pattern,
                        recursive = TRUE, full.names = TRUE)
csv_paths <- csv_paths[!str_detect(csv_paths, "__MACOSX")]

# The same file in two folders would double the data
dups <- basename(csv_paths)[duplicated(basename(csv_paths))]
if (length(dups) > 0) {
  warning("Same file name in more than one folder (only the first is used): ",
          paste(unique(dups), collapse = ", "))
  csv_paths <- csv_paths[!duplicated(basename(csv_paths))]
}

message(length(csv_paths), " FLUXMET_DD files found")


# Read and stack all sites -----------------------------------------------------
# Different FLUXNET releases can have different columns. bind_rows() fills
# missing ones with NA.

fluxnet_daily <- csv_paths |>
  set_names(basename) |>
  map(read_flux_csv, .progress = TRUE) |>
  list_rbind(names_to = "file") |>
  mutate(
    site_id            = site_from_filename(file),
    network            = network_from_filename(file),
    data_source        = "FLUXNET",
    data_source_detail = paste("FLUXNET", network),
    date               = fluxnet_date(TIMESTAMP),
    .before = 1
  )

# One site in more than one file (e.g. two releases) would give duplicate days
site_files <- fluxnet_daily |>
  distinct(site_id, file) |>
  count(site_id, name = "n_files") |>
  filter(n_files > 1)

if (nrow(site_files) > 0) {
  warning(nrow(site_files), " sites occur in more than one file, check: ",
          paste(site_files$site_id, collapse = ", "))
}

# Saving as qs2 file for quick reading and writing of large data file
save_qs2(fluxnet_daily, file.path(paths$flux_out, "fluxnet_daily.qs2"))


# Soil temperature to long format ----------------------------------------------
# TS_F_MDS_n are the soil temperature values (QC columns excluded here and added
# back below). The probe number n is site-specific and does not mean the same
# depth everywhere.

ts_cols <- str_subset(names(fluxnet_daily), "^TS_F_MDS_[0-9]+$")
qc_cols <- str_subset(names(fluxnet_daily), "^TS_F_MDS_[0-9]+_QC$")

if (length(ts_cols) == 0) stop("No TS_F_MDS_n columns found.")
if (length(qc_cols) == 0) stop("No TS_F_MDS_n_QC columns found, check the file format.")

ts_values <- fluxnet_daily |>
  select(site_id, date, all_of(ts_cols)) |>
  pivot_longer(all_of(ts_cols), names_to = "ts_var", values_to = "ts",
               values_drop_na = TRUE)

# In daily FLUXNET files the QC column is the share of good-quality ts measures
ts_qc <- fluxnet_daily |>
  select(site_id, date, all_of(qc_cols)) |>
  pivot_longer(all_of(qc_cols), names_to = "ts_var", values_to = "ts_qc") |>
  mutate(ts_var = str_remove(ts_var, "_QC$"))

ts_long <- ts_values |>
  left_join(ts_qc, by = c("site_id", "date", "ts_var")) |>
  mutate(ts_index = as.integer(str_extract(ts_var, "[0-9]+$")))

rm(ts_values, ts_qc)   # free memory, these can be large


# Attach probe depths ----------------------------------------------------------
# For every day we use the depth that was valid on that day (the latest
# start_date on or before the date). Days before the first start_date, or probes
# without a start date, get the earliest depth listed for that probe.

# The probe table from 01a uses the exact column names (e.g. TS_F_MDS_1), so it
# joins on ts_var directly.
ts_depths <- read_csv(file.path(paths$flux_out, "fluxnet_probe_depths.csv"),
                      show_col_types = FALSE) |>
  filter(probe_type == "TS") |>
  rename(ts_var = variable)

ts_depths_dated <- ts_depths |>
  filter(!is.na(start_date)) |>
  select(site_id, ts_var, start_date, depth_cm)

ts_depths_first <- ts_depths |>
  arrange(site_id, ts_var, start_date) |>
  distinct(site_id, ts_var, .keep_all = TRUE) |>
  select(site_id, ts_var, depth_cm_first = depth_cm)

ts_long <- ts_long |>
  left_join(ts_depths_dated,
            by = join_by(site_id, ts_var, closest(date >= start_date))) |>
  left_join(ts_depths_first, by = c("site_id", "ts_var")) |>
  mutate(depth_cm = coalesce(depth_cm, depth_cm_first),
         data_source = "FLUXNET") |>
  add_depth_bin() |>
  select(site_id, date, data_source, ts_var, ts_index, depth_cm, depth_bin, ts, ts_qc)

n_no_depth <- ts_long |>
  filter(is.na(depth_cm)) |>
  distinct(site_id, ts_var)
message(nrow(n_no_depth), " site/probe combinations have no depth (see QA overview)")

save_qs2(ts_long, file.path(paths$flux_out, "fluxnet_ts_long.qs2"))


# QA: one row per site ----------------------------------------------------------

site_overview <- fluxnet_daily |>
  group_by(site_id, network, file) |>
  summarise(
    n_days     = n(),
    first_date = min(date, na.rm = TRUE),
    last_date  = max(date, na.rm = TRUE),
    # number of variables with at least one value at this site
    n_vars_with_data = sum(colSums(!is.na(pick(everything()))) > 0),
    .groups = "drop"
  ) |>
  left_join(
    ts_long |>
      group_by(site_id) |>
      summarise(
        n_ts_probes          = n_distinct(ts_var),
        n_ts_probes_no_depth = n_distinct(ts_var[is.na(depth_cm)]),
        n_days_with_ts       = n_distinct(date),
        ts_first_date        = min(date),
        ts_last_date         = max(date),
        depths_cm            = paste(sort(unique(depth_cm)), collapse = ", ")
      ),
    by = "site_id"
  ) |>
  mutate(has_ts = !is.na(n_ts_probes)) |>
  arrange(site_id)

write_qa(site_overview, file.path(paths$flux_qa, "fluxnet_site_overview.csv"))

message(sum(site_overview$has_ts), " sites with soil temperature data, ",
        sum(!site_overview$has_ts), " without")
# CA_Tvc has no TS probes, all others have at least 1
# All but one site have at least 1 probe between 1-5cm, the final site has 15 and 20 cm probes only



# QA: which variables does each site have? --------------------------------------
# Number of days with a non-missing value. A column can exist but be completely
# empty (all -9999), so checking the column names alone is not enough.
# DECISION: which variables to check. Each entry is a regular expression; a site
# counts a day if any matching column has a value (e.g. any TS_F_MDS_n).

check_vars <- c(
  NEE_CUT      = "^NEE_CUT_REF$", #constant U threshold for gap-filling
  NEE_VUT      = "^NEE_VUT_REF$", #variable U threshold for gap-filling
  GPP_CUT      = "^GPP_NT_CUT_REF$",
  GPP_VUT      = "^GPP_NT_VUT_REF$",
  RECO_CUT     = "^RECO_NT_CUT_REF$",
  RECO_VUT     = "^RECO_NT_VUT_REF$",
  TA       = "^TA_F$",                  # air temperature, gap-filled
  P        = "^P_F$",                   # precipitation (daily files have P_F, not P)
  SW_IN    = "SW_IN_F_MDS", #gap filled average of half hourly data
  SW_OUT    = "SW_OUT",
  TS       = "^TS_F_MDS_[0-9]+$",
  SWC      = "^SWC_F_MDS_[0-9]+$"
)

site_variables <- check_vars |>
  imap(\(pattern, label) {
    cols <- str_subset(names(fluxnet_daily), pattern)
    if (length(cols) == 0) {
      return(distinct(fluxnet_daily, site_id) |> mutate(variable = label, n_days = 0L))
    }
    fluxnet_daily |>
      mutate(has_value = if_any(all_of(cols), \(x) !is.na(x))) |>
      group_by(site_id) |>
      summarise(n_days = sum(has_value), .groups = "drop") |>
      mutate(variable = label)
  }) |>
  list_rbind() |>
  pivot_wider(names_from = variable, values_from = n_days, names_prefix = "n_days_") |>
  arrange(site_id)

write_qa(site_variables, file.path(paths$flux_qa, "fluxnet_site_variables.csv"))

# Number of sites with at least one day of each variable
site_variables |>
  summarise(across(starts_with("n_days_"), \(x) sum(x > 0))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n_sites",
               names_prefix = "n_days_")


# QA: sites without NEE ------------------------------------------------------------
# Sites with no day of NEE_VUT_REF. The file name is added so the site's file is
# easy to find. any_nee_column shows whether the site has values in any other
# NEE column (e.g. NEE_CUT_REF), which would mean only the VUT version is missing.

nee_cols <- str_subset(names(fluxnet_daily), "^NEE_CUT")

sites_without_nee <- site_variables |>
  filter(n_days_NEE_CUT == 0) |>
  left_join(distinct(fluxnet_daily, site_id, file), by = "site_id") |>
  left_join(
    fluxnet_daily |>
      group_by(site_id) |>
      summarise(any_nee_column = any(!is.na(pick(all_of(nee_cols)))), .groups = "drop"),
    by = "site_id"
  ) |>
  select(site_id, file, any_nee_column, everything())

write_qa(sites_without_nee, file.path(paths$flux_qa, "fluxnet_sites_without_nee.csv"))

message(nrow(sites_without_nee), " sites without NEE: ",
        paste(sites_without_nee$site_id, collapse = ", "))

sites_without_nee

# Need to find if NEE is named something else for these sites
# only have NEE_VUT, while all others have NEE_CUT, but not NEE_VUT








# Figure: soil temperature availability per site and year -----------------------
# A coloured cell means at least one non-missing TS value in that year.

ts_yearly <- ts_long |>
  mutate(year = year(date)) |>
  count(site_id, year, name = "n_values")

site_order <- ts_yearly |>
  group_by(site_id) |>
  summarise(first_year = min(year)) |>
  arrange(desc(first_year)) |>        # earliest sites at the top of the plot
  pull(site_id)

p_heatmap <- ts_yearly |>
  mutate(site_id = factor(site_id, levels = site_order)) |>
  ggplot(aes(x = year, y = site_id)) +
  geom_tile(fill = "steelblue", colour = "white", linewidth = 0.2) +
  scale_x_continuous(limits = c(2010, 2026), breaks = scales::pretty_breaks(n = 15), expand = c(0, 0)) +
  labs(
    title    = "Annual soil temperature data availability (FLUXNET)",
    subtitle = "A coloured cell indicates at least one non-missing TS measurement during that year",
    x = "Year",
    y = "Site"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid  = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title  = element_text(face = "bold")
  );p_heatmap

# Height grows with the number of sites so labels stay readable
ggsave(file.path(paths$flux_fig, "ts_availability_heatmap.png"),
       p_heatmap, width = 10, height = max(4, 0.2 * length(site_order) + 2),
       dpi = 300, limitsize = FALSE)
