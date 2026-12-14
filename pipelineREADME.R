# # SSECR Arctic-Boreal synthesis group: flux data pipeline
# 
# This repository downloads, processes and joins daily eddy-covariance flux and
# meteorological data (FLUXNET and non-FLUXNET sources) for Arctic-Boreal sites,
# with a focus on soil temperature records and probe depths.
# 
# **Please `git pull` before you start working.**
# 
# 
# ## Quick start
# 
# 1. Open the RStudio project (`.Rproj`). This sets the working directory to the
#    project root, which `source("helper_functions.R")` at the top of every script
#    relies on. All folder paths are relative to the project root.
# 2. Install the packages once.
#    ```r
#    install.packages(c("tidyverse", "qs2", "googledrive", "scales"))
#    ```
# 3. Run the scripts in numerical order. Each script reads the output folder of
#    the step before it and creates its own output folders, so nothing has to be
#    created by hand.
# 
# 
# ## Repository structure
# 
# ```
# ssecr-arctic-boreal/
# ├── README.md
# ├── .gitignore
# ├── helper_functions.R                  shared folder paths and helper functions
# ├── 00_download_data.R
# ├── 01a_process_fluxnet_metadata.R
# ├── 01b_process_fluxnet_data.R
# ├── 02a_process_nonfluxnet_TEMPLATE.R   copy once per non-FLUXNET source
# ├── 03a_join_flux_data.R
# ├── 03b_summarize_joined_data.R
# │
# │   (created by the scripts, not in git)
# ├── 00_output/
# │   ├── 00_raw_data/
# │   └── 00_qa/
# ├── 01_output/
# │   ├── 01_processed_fluxnet_data/
# │   ├── 01_figures/
# │   └── 01_qa/
# ├── 02_output/
# │   ├── 02_processed_nonfluxnet_data/
# │   ├── 02_figures/
# │   └── 02_qa/
# └── 03_output/
#     ├── 03_joined_flux_data/
#     ├── 03_figures/
#     └── 03_qa/
# ```
# 
# ### Conventions
# 
# - Script numbers match output folder numbers. `01b_...R` writes to `01_output/`.
# - Each step reads only from earlier output folders and never changes them.
#   `00_output/00_raw_data/` is never edited by hand.
# - Letters (`a`, `b`, ...) split one step into sub-steps that run in that order.
# - `NN_figures/` holds plots, `NN_qa/` holds small csv tables for checking the
#   data (counts, overlaps, missing values). Processed data go in the data folder.
# - Large tables are saved as `.qs2` (fast to read and write), small tables as `.csv`.
# - All folder paths are defined once in `helper_functions.R`.
# - Output folders are in `.gitignore`. Data live on the shared Google Drive and
#   everyone recreates the outputs by running the scripts.
# - Places where the group still has to agree on something are marked
#   `DECISION` in the code. Places that need source-specific code are marked `TODO`.
# 
# 
# ## Scripts
# 
# ### `00_download_data.R`
# Logs in to Google Drive with your own account, lists all zip, csv and xlsx files
# in the shared Drive folders (`drive_folder_ids`, including subfolders), and downloads only files that are
# new or changed since the last run. Zip files are unzipped into
# `00_output/00_raw_data/<zip name>/`, keeping only the daily FLUXMET file, the site BIF
# file, the daily BIFVARINFO file and the data license (setting `keep_in_zip`).
# The half-hourly, weekly, monthly, yearly and ERA5 files are skipped because the
# half-hourly files alone are several hundred MB per site. If the selection
# (`keep_in_zip`) changes, zips are unzipped again on the next run. Other files go to
# `00_output/00_raw_data/drive_files/`. A log of what was downloaded is written
# to `00_output/00_qa/download_log.csv`.
# 
# If you downloaded the FLUXNET folders by hand, unzip each one into
# `00_output/00_raw_data/<folder name>/` and start at script 01a.
# 
# ### `01a_process_fluxnet_metadata.R`
# Works with the two metadata file types in each FLUXNET zip. Both are in BIF
# format and are pivoted from long to wide (the values in `VARIABLE` become column
# names, the values in `DATAVALUE` fill the rows).
# 
# - The site BIF file (`*_FLUXNET_BIF_*.csv`) gives one wide table per variable
#   group and a site table with name, network, coordinates, elevation, IGBP class,
#   climate and UTC offset.
# - The daily variable info file (`*_FLUXNET_BIFVARINFO_DD_*.csv`) describes every
#   column of the daily data. Its variable names are the exact column names
#   (`TS_F_MDS_1`, `SWC_F_MDS_1`, ...) with the sensor height in m, so the depth of
#   every soil temperature and soil water content probe can be read directly,
#   including the date from which each depth is valid.
# 
# Outputs
# - `fluxnet_bif_wide.rds`, `fluxnet_site_info.csv`, `fluxnet_var_info_dd.csv`, `fluxnet_probe_depths.csv`
# - QA tables on probes without a depth, probes that changed depth, and how often each depth occurs
# - `probe_depth_distribution.png`, a histogram of TS and SWC probe depths to help decide on depth bins
# 
# ### `01b_process_fluxnet_data.R`
# Reads and stacks the daily FLUXMET files of all sites, turns `-9999` into `NA`,
# converts `TIMESTAMP` to a date, and adds `site_id` and `data_source`. Soil
# temperature (`TS_F_MDS_n` and its QC column) is also reshaped into a long table
# with one row per site, day and probe, and each row gets the probe depth that was
# valid on that day plus a depth bin.
# 
# Outputs
# - `fluxnet_daily.qs2` (all variables, wide) and `fluxnet_ts_long.qs2` (soil temperature, long)
# - `fluxnet_site_overview.csv` (period, number of days, TS probes and depths per site)
# - `fluxnet_site_variables.csv` (number of days with data per site for NEE, GPP, RECO, air temperature, precipitation, radiation, TS and SWC)
# - `ts_availability_heatmap.png`
# 
# ### `02a_process_nonfluxnet_TEMPLATE.R`
# Template for one non-FLUXNET source (e.g. Arctic Data Center, data from a PI).
# Copy it, rename it (`02a_process_arctic_data_center.R`, `02b_process_pi_contributed.R`,
# ...) and fill in the `TODO` parts. It renames columns to FLUXNET names, merges
# flux and meteorological files per site, aggregates half-hourly data to daily
# means with a minimum coverage rule, and writes daily and soil temperature
# tables in the same layout as the FLUXNET outputs.
# 
# ### `03a_join_flux_data.R`
# Stacks the FLUXNET and non-FLUXNET daily tables. Where the same site and day
# come from more than one source, one source is kept according to
# `source_priority`, and the overlaps are listed in a QA table. Saves
# `all_sites_daily.qs2` and `all_sites_ts_long.qs2`.
# 
# ### `03b_summarize_joined_data.R`
# Summarises the joined data per site (sources, period, number of days, probe
# depths), reports how complete key variables are, and plots soil temperature
# availability by source and probe depths per site.
# 
# 
# ## Main outputs
# 
# | File | Content |
# |---|---|
# | `03_output/03_joined_flux_data/all_sites_daily.qs2` | One row per site and day, all variables, with `data_source` |
# | `03_output/03_joined_flux_data/all_sites_ts_long.qs2` | Soil temperature, one row per site, day and probe, with `depth_cm` and `depth_bin` |
# 
# Read them with
# ```r
# all_sites_daily <- qs2::qs_read("03_output/03_joined_flux_data/all_sites_daily.qs2")
# ```
# 
# 
# ## Open decisions
# 
# - Depth bins (`depth_breaks_cm` in `helper_functions.R`), to be set after looking at `probe_depth_distribution.png`
# - Which Drive folders to download from (`drive_folder_ids` in script 00). For now only the FLUXNET_data folder is used; check whether the project folder (`1IFOJOUNOeNzQ35feaRyhcOSVgZCa6odZ`) also holds data we need
# - Which variables to check in `fluxnet_site_variables.csv` in 01b
# - Whether to keep the ERA5 daily files (climate back to 1981) in addition to the FLUXMET files
# - Whether soil water content (`SWC_F_MDS_n`) also gets a long table with depths, like soil temperature
# - Minimum daily coverage when aggregating non-FLUXNET half-hourly data (now 80%)
# - Fixed list of `data_source` names and the priority when sources overlap
# - Whether non-FLUXNET soil temperature columns keep their own names (`TS_1`) or are renamed to the FLUXNET daily names (`TS_F_MDS_1`), given that they are not MDS gap-filled
# - Which variables to include in the completeness table in 03b
# 
# 
# ## FLUXNET data files
# 
# Each FLUXNET zip contains, per site, flux and met data (`FLUXMET`), variable
# information (`BIFVARINFO`) and downscaled ERA5 data (`ERA5`), each at five time
# resolutions (`HH`, `DD`, `WW`, `MM`, `YY`), plus one site metadata file (`BIF`),
# a README and the data license. File names follow
# `[network]_[site]_FLUXNET_[type]_[resolution]_[first year]-[last year]_[ONEFlux version]_[release].csv`.
# Missing values are `-9999`, and time is local standard time without daylight saving.
# 
# ## Data use and citation
# 
# FLUXNET data are shared under CC-BY-4.0. Every publication must cite each site's
# dataset (with its DOI) in the reference list and include the FLUXNET
# acknowledgment text, plus network-specific text (e.g. for AmeriFlux). See
# `DATA_POLICY_LICENSE_AND_INSTRUCTIONS.txt`, which is kept in each site's folder
# in `00_output/00_raw_data/`.
# 
# ## AI use
# 
# Scripts were created or improved with the claude.ai chat interface (Claude
# Opus 5.5). See the header of each script.
