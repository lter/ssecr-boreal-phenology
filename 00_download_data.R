# ==============================================================================
# SSECR Arctic-Boreal synthesis group
# Author of this script: Taylor Michael
# Contributors to this script:

# Aim of this script: Download the flux data from the shared Google Drive
#                     folder, unzip it and save it to 00_output/00_raw_data
# AI use: For this script, the author used the claude.ai chat interface
#         (Model Claude Opus 5.5) to create / improve their code
# ==============================================================================
#
# Input:  Shared Google Drive folders (zip, csv and xlsx files, incl. subfolders)
# Output: 00_output/00_raw_data/<zip name>/   unzipped FLUXNET files, one folder per zip
#         00_output/00_raw_data/drive_files/  csv / xlsx files that were not zipped
#         00_output/00_qa/download_log.csv    what was downloaded or skipped, and when
#
# A file is only downloaded again if it changed on the Drive since the last run
# (checked against download_log.csv), so re-running this script is quick.
#
# Downloaded the FLUXNET folders by hand in the browser instead? Unzip each one
# into 00_output/00_raw_data/<folder name>/ and go straight to script 01a.
#
# IMPORTANT NOTE! Please don't forget to "GIT PULL" before you start working
# ------------------------------------------------------------------------------

library(tidyverse)
library(googledrive)

source("helper_functions.R")


# Settings ---------------------------------------------------------------------

# Google Drive folders to search (including their subfolders). A file found in
# more than one folder is downloaded only once.
# TODO / CHECK: for now only the "FLUXNET_data" folder (from
# 01_download-read-FLUXNET-data.R) is used. The project folder below holds the
# data-inventory sheet and was used in the earlier import scripts. Check whether
# it contains flux data we need (e.g. non-FLUXNET files or FLUXNET zips not in
# FLUXNET_data). If so, remove the # in front of it.
drive_folder_ids <- c(
  fluxnet_data  = "1nCv5vN4exgnU9f8yHEg7eEC77oaL4y2R"
)

make_dirs(paths$raw, paths$raw_qa)
log_path <- file.path(paths$raw_qa, "download_log.csv")

# Which files to keep from inside each zip. A FLUXNET zip holds, per site,
#   FLUXMET_[HH|DD|WW|MM|YY]      flux and met data at 5 time resolutions
#   BIFVARINFO_[HH|DD|WW|MM|YY]   variable info (units, sensor heights) for each
#   ERA5_[HH|DD|WW|MM|YY]         downscaled ERA5 met data from 1981 onwards
#   BIF                           site metadata
#   README, DATA_POLICY_LICENSE_AND_INSTRUCTIONS
# The half-hourly files alone are several hundred MB per site, so we keep only
# what the pipeline uses, plus the license file (needed for data citation).
# DECISION: add "|ERA5_DD" if we want the long-term ERA5 daily climate
# (the FLUXMET files already contain ERA5 values for the measurement years).
# Set to "." to keep everything.
keep_in_zip <- "(FLUXMET_DD_|_BIF_|BIFVARINFO_DD_|DATA_POLICY)"

# If keep_in_zip changes between runs, zips are unzipped again automatically
# (the pattern is stored in the download log).


# Authenticate -----------------------------------------------------------------
# Each person uses their own Google account. The first time, a browser window
# opens and you must tick the box that gives access to your Drive files.

drive_auth()


# List files on the Drive ------------------------------------------------------

drive_files <-
  map(drive_folder_ids, \(id) drive_ls(as_id(id), recursive = TRUE)) |>
  list_rbind() |>
  distinct(id, .keep_all = TRUE) |>
  filter(str_detect(name, regex("\\.(zip|csv|xlsx)$", ignore_case = TRUE))) |>
  mutate(
    drive_id       = as.character(id),
    # rounded to whole seconds so it compares cleanly with the saved log
    drive_modified = floor_date(ymd_hms(map_chr(drive_resource, "modifiedTime")), "second"),
    is_zip         = str_detect(name, regex("\\.zip$", ignore_case = TRUE)),
    local_path     = if_else(
      is_zip,
      file.path(paths$raw, str_remove(name, regex("\\.zip$", ignore_case = TRUE))),
      file.path(paths$raw, "drive_files", name)
    )
  )

message(nrow(drive_files), " files found on the Drive (",
        sum(drive_files$is_zip), " zip files)")

# The same file name in two Drive subfolders would overwrite each other locally
dup_names <- drive_files$name[duplicated(drive_files$name)]
if (length(dup_names) > 0) {
  warning("Same file name in more than one Drive folder, check these: ",
          paste(unique(dup_names), collapse = ", "))
}


# Compare with the last download -----------------------------------------------

if (file.exists(log_path)) {
  old_log <- read_csv(log_path, show_col_types = FALSE,
                      col_types = cols(keep_pattern = col_character())) |>
    select(drive_id, last_drive_modified = drive_modified, any_of("keep_pattern"))
} else {
  old_log <- data.frame(drive_id = character(),
                        last_drive_modified = as.POSIXct(character(), tz = "UTC"))
}
if (!"keep_pattern" %in% names(old_log)) old_log$keep_pattern <- NA_character_

drive_files <- drive_files |>
  left_join(old_log, by = "drive_id") |>
  mutate(
    up_to_date = file.exists(local_path) &
      !is.na(last_drive_modified) &
      last_drive_modified >= drive_modified &
      # zips are unzipped again if the selection of files to keep changed
      (!is_zip | coalesce(keep_pattern == keep_in_zip, FALSE)) #check against only the daily (_DD) data
  )

message(sum(!drive_files$up_to_date), " files are new or changed and will be downloaded")


# Download and unzip (only download new or changed files) -----------------------------------------------------------

status <- character(nrow(drive_files))

for (i in seq_len(nrow(drive_files))) {
  f <- drive_files[i, ]

  if (f$up_to_date) {
    message("Up to date, skipping: ", f$name)
    status[i] <- "up to date"
    next
  }

  if (f$is_zip) {
    temp_zip <- tempfile(fileext = ".zip")
    drive_download(as_id(f$drive_id), path = temp_zip, overwrite = TRUE)

    files_in_zip <- unzip(temp_zip, list = TRUE)$Name
    files_keep <- files_in_zip[
      str_detect(files_in_zip, keep_in_zip) & #only keep daily (_DD) data
        !str_detect(files_in_zip, "__MACOSX") &   # junk from zips made on a Mac
        !str_ends(files_in_zip, "/")              # folders inside the zip
    ]

    if (length(files_keep) == 0) {
      warning("No files matching '", keep_in_zip, "' in ", f$name)
    }

    unlink(f$local_path, recursive = TRUE)   # remove the old version first
    make_dirs(f$local_path)
    unzip(temp_zip, files = files_keep, exdir = f$local_path, junkpaths = TRUE)
    unlink(temp_zip)

    status[i] <- paste0("downloaded, ", length(files_keep), " files unzipped")
  } else {
    make_dirs(dirname(f$local_path))
    drive_download(as_id(f$drive_id), path = f$local_path, overwrite = TRUE)
    status[i] <- "downloaded"
  }
}


# Save the download log --------------------------------------------------------

download_log <- drive_files |>
  mutate(
    status     = status,
    checked_on   = Sys.time(),
    keep_pattern = if_else(is_zip, keep_in_zip, NA_character_)
  ) |>
  select(drive_id, file_name = name, drive_modified, local_path, status,
         checked_on, keep_pattern)

write_qa(download_log, log_path)

count(download_log, status)
#33 files, one of which is the metadata file, 32 flux sites
