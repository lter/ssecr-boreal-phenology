# ==============================================================================
# SSECR Arctic-Boreal synthesis group
# Author of this script: Taylor Michael, including adapted code from Nathalie Triches
# Contributors to this script:

# Aim of this script: Pivot the FLUXNET metadata (BIF) files to wide format,
#                     build a site information table, and extract the depth of
#                     every soil temperature (TS) and soil water content (SWC)
#                     probe
# AI use: For this script, the author used the claude.ai chat interface
#         (Model Claude Opus 5.5) to create / improve their code
# ==============================================================================
#
# Input:  00_output/00_raw_data/**/*_FLUXNET_BIF_*.csv            site metadata
#         00_output/00_raw_data/**/*_FLUXNET_BIFVARINFO_DD_*.csv  variable info, daily files
# Output: 01_output/01_processed_fluxnet_data/fluxnet_bif_wide.rds
#           list with one wide table per VARIABLE_GROUP of the site BIF files
#         01_output/01_processed_fluxnet_data/fluxnet_site_info.csv
#           one row per site: name, network, coordinates, IGBP, climate, UTC offset
#         01_output/01_processed_fluxnet_data/fluxnet_var_info_dd.csv
#           one row per site, variable and start date (all variables of the DD files)
#         01_output/01_processed_fluxnet_data/fluxnet_probe_depths.csv
#           TS and SWC probes only, with depth in cm
#         01_output/01_qa/probe_depth_changes.csv, probe_depth_counts.csv,
#           probes_without_depth.csv
#         01_output/01_figures/probe_depth_distribution.png
#
# About the files (from the FLUXNET README in each zip):
# - Both file types are "long", with the columns SITE_ID, GROUP_ID,
#   VARIABLE_GROUP, VARIABLE and DATAVALUE. All rows that share a GROUP_ID
#   describe one thing (e.g. one variable), so we pivot to wide with VARIABLE as
#   the new column names and one row per GROUP_ID.
# - The site BIF file holds site metadata (LOCATION, IGBP, CLIM_AVG, ...).
# - The BIFVARINFO_DD file describes each column of the daily FLUXMET file. Its
#   VAR_INFO_VARNAME is the exact column name (e.g. TS_F_MDS_1), and
#   VAR_INFO_HEIGHT is the height in m (negative = below the soil surface).
#   The index n in TS_F_MDS_n increases with depth, 1 is the shallowest.
#   Example CA-ARB: TS_F_MDS_1 = -0.02 m, ..., TS_F_MDS_6 = -1 m.
# - BIFVARINFO files contain special characters (e.g. the micro sign in units),
#   so they are read as latin1.
#
# IMPORTANT NOTE! Please don't forget to "GIT PULL" before you start working
# ------------------------------------------------------------------------------

library(tidyverse)

source("helper_functions.R")

make_dirs(paths$flux_out, paths$flux_fig, paths$flux_qa)


# Helper: read and pivot metadata BIF files --------------------------------------

# Reads one or more BIF-format files as text and stacks them
read_bif_files <- function(file_paths) {
  file_paths |>
    set_names(basename) |>
    map(\(p) read_csv(p,
                      col_types = cols(.default = col_character()),
                      locale = locale(encoding = "latin1"))) |>
    list_rbind(names_to = "bif_file")
}

# Pivots one long BIF table to wide: one row per GROUP_ID, VARIABLE as columns.
# If a VARIABLE occurs twice within one GROUP_ID, the values are pasted
# together with "; " so nothing is lost silently.
pivot_bif_wide <- function(bif_long) {
  pivot_wider(
    bif_long,
    id_cols     = c(bif_file, SITE_ID, GROUP_ID, VARIABLE_GROUP),
    names_from  = VARIABLE,
    values_from = DATAVALUE,
    values_fn   = \(x) paste(unique(x), collapse = "; ")
  )
}


# Find the files ---------------------------------------------------------------

bif_paths <- list.files(paths$raw, pattern = "_FLUXNET_BIF_.*\\.csv$",
                        recursive = TRUE, full.names = TRUE)

varinfo_paths <- list.files(paths$raw, pattern = "_FLUXNET_BIFVARINFO_DD_.*\\.csv$",
                            recursive = TRUE, full.names = TRUE)

message(length(bif_paths), " site BIF files and ",
        length(varinfo_paths), " BIFVARINFO_DD files found")


# Site BIF files: pivot to wide, one table per variable group ------------------
# One giant wide table would have hundreds of mostly empty columns, so we make a
# list with one wide table per VARIABLE_GROUP instead.

bif_long <- read_bif_files(bif_paths)

bif_wide <- bif_long |>
  split(bif_long$VARIABLE_GROUP) |>
  map(pivot_bif_wide)

names(bif_wide)   # all variable groups available
# 
# saveRDS(bif_wide, file.path(paths$flux_out, "fluxnet_bif_wide.rds"))


# Site information table -------------------------------------------------------
# Single-value site metadata, one row per site. Variables are taken from the
# long table directly so a group that is missing at one site does not matter.

site_vars <- c(
  "SITE_NAME", "PRODUCT_SOURCE_NETWORK", "COUNTRY", "STATE",
  "LOCATION_LAT", "LOCATION_LONG", "LOCATION_ELEV",
  "IGBP", "CLIMATE_KOEPPEN", "MAT", "MAP", "UTC_OFFSET",
  "PRODUCT_FIRST_YEAR", "PRODUCT_LAST_YEAR", "PRODUCT_ONEFLUX_VERSION"
)

site_info <- bif_long |>
  filter(VARIABLE %in% site_vars) |>
  distinct(site_id = SITE_ID, VARIABLE, DATAVALUE) |>
  pivot_wider(names_from = VARIABLE, values_from = DATAVALUE,
              values_fn = \(x) paste(unique(x), collapse = "; ")) |>
  mutate(across(any_of(c("LOCATION_LAT", "LOCATION_LONG", "LOCATION_ELEV",
                         "MAT", "MAP", "UTC_OFFSET",
                         "PRODUCT_FIRST_YEAR", "PRODUCT_LAST_YEAR")),
                as.numeric)) |>
  select(site_id, any_of(site_vars)) |>
  arrange(site_id)

write_csv(site_info, file.path(paths$flux_out, "fluxnet_site_info.csv"))


# Variable information of the daily files --------------------------------------

var_info <- read_bif_files(varinfo_paths) |>
  filter(VARIABLE_GROUP == "GRP_VAR_INFO") |>
  pivot_bif_wide()

for (v in c("VAR_INFO_VARNAME", "VAR_INFO_HEIGHT", "VAR_INFO_DATE",
            "VAR_INFO_MODEL", "VAR_INFO_UNIT", "VAR_INFO_DEFINITION")) {
  if (!v %in% names(var_info)) var_info[[v]] <- NA_character_
}

var_info <- var_info |>
  transmute(
    site_id    = SITE_ID,
    variable   = VAR_INFO_VARNAME,
    height_m   = as.numeric(VAR_INFO_HEIGHT),
    # VAR_INFO_DATE is YYYYMMDD or YYYYMMDDHHMM, the first 8 characters are the day
    start_date = as.Date(str_sub(VAR_INFO_DATE, 1, 8), format = "%Y%m%d"),
    unit       = VAR_INFO_UNIT,
    sensor     = VAR_INFO_MODEL,
    definition = VAR_INFO_DEFINITION,
    bif_file
  )

write_csv(var_info, file.path(paths$flux_out, "fluxnet_var_info_dd.csv"))


# Soil probe depths (TS and SWC) -----------------------------------------------
# Keeps the value columns only (QC columns repeat the same height).
# variable matches the daily data column name exactly, so script 01b can join
# on it directly. depth_cm is positive below the surface.

probe_depths <- var_info |>
  filter(str_detect(variable, "^(TS|SWC)_F_MDS_[0-9]+$")) |>
  mutate(
    probe_type = str_extract(variable, "^(TS|SWC)"),
    probe_n    = as.integer(str_extract(variable, "[0-9]+$")),
    depth_cm   = -height_m * 100
  ) |>
  arrange(site_id, probe_type, probe_n, start_date) |>
  distinct(site_id, variable, start_date, .keep_all = TRUE) |>
  select(site_id, probe_type, variable, probe_n, start_date, depth_cm, sensor)

write_csv(probe_depths, file.path(paths$flux_out, "fluxnet_probe_depths.csv"))

probe_depths |>
  distinct(site_id, probe_type, variable) |>
  count(probe_type, name = "n_probes")


# QA: probes without a depth ----------------------------------------------------

probes_without_depth <- probe_depths |>
  filter(is.na(depth_cm))

write_qa(probes_without_depth, file.path(paths$flux_qa, "probes_without_depth.csv"))
message(nrow(probes_without_depth), " probe entries have no depth")


# QA: did probe depths change over time? ----------------------------------------
# If a sensor was moved, the same column measures at different depths in
# different years. Script 01b uses the depth that was valid on each date.

probe_depth_changes <- probe_depths |>
  group_by(site_id, variable) |>
  summarise(
    n_entries = n(),
    n_depths  = n_distinct(depth_cm),
    depths_cm = paste(unique(depth_cm), collapse = ", "),
    .groups   = "drop"
  ) |>
  filter(n_depths > 1)

write_qa(probe_depth_changes, file.path(paths$flux_qa, "probe_depth_changes.csv"))
message(nrow(probe_depth_changes), " probes changed depth over time")
# These duplicate depths per probe are usually in the same magnitude
# If we bin sensor depths for comparability across the sites, this may be resolved but worth rechecking


# QA: which depths are used? (input for the binning decision) -----------------

probe_depth_counts <- probe_depths |>
  distinct(site_id, probe_type, variable, depth_cm) |>
  count(probe_type, depth_cm, name = "n_probes") |>
  arrange(probe_type, depth_cm)

write_qa(probe_depth_counts, file.path(paths$flux_qa, "probe_depth_counts.csv"))

p_depths <- probe_depths |>
  distinct(site_id, probe_type, variable, depth_cm) |>
  filter(!is.na(depth_cm)) |>
  ggplot(aes(x = depth_cm)) +
  geom_histogram(binwidth = 1, fill = "steelblue", colour = "white") +
  facet_wrap(~ probe_type, ncol = 1, scales = "free_y",
             labeller = as_labeller(c(SWC = "Soil water content (SWC)",
                                      TS  = "Soil temperature (TS)"))) +
  labs(
    title    = "Depth of soil probes across FLUXNET sites",
    subtitle = "One count per site and probe (1 cm bins)",
    x = "Depth below surface (cm)",
    y = "Number of probes"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(paths$flux_fig, "probe_depth_distribution.png"),
       p_depths, width = 8, height = 6, dpi = 300)
