# 01_download.R
# two occurrence downloads from GBIF, saved as zip files
#
# download 1: insect records (class Insecta) in Tompkins County, NY
# download 2: records of ALL taxa in Tompkins County to measure observer effort
#
# run in project root
# needs GBIF credentials in ~/.Renviron 

library(rgbif)


# ONE. settings
insecta_key <- 216

# using iNaturalist research-grade observations dataset on GBIF
inat_dataset_key <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"

# Tompkins County in GADM (will use county polygon instead of bounding box)
tompkins_gid <- "USA.33.56_1"

raw_dir <- "data-raw/raw"

# recording download keys/DOIs -> README & "about" tab will cite from here
log_file <- "data-raw/download_log.csv"

credentials <- Sys.getenv(c("GBIF_USER", "GBIF_PWD", "GBIF_EMAIL"))

# filters (for both downloads)
shared_filters <- pred_and(
  pred("datasetKey", inat_dataset_key),
  pred("gadm", tompkins_gid),
  pred("hasCoordinate", TRUE),
  pred("occurrenceStatus", "PRESENT")
)


# TWO. request donwload

# if the log file  exists, reuse keys
if (file.exists(log_file)) {
  download_log <- read.csv(log_file)
  key_insects <- download_log$key[download_log$name == "insects"]
  key_effort <- download_log$key[download_log$name == "effort"]
} else {
  # download 1. insects
  request_insects <- occ_download(
    shared_filters,
    pred("taxonKey", insecta_key),
    format = "DWCA" # DWCA for multimedia.txt (need photo URLs and licenses)
  )
  # download 2. all taxa
  request_effort <- occ_download(
    shared_filters,
    format = "SIMPLE_CSV" # simple_csv sufficient here (no multimedia needed)
  )
  key_insects <- as.character(request_insects)
  key_effort <- as.character(request_effort)
}


# THREE. processing

# check until success, return metadata
meta_insects <- occ_download_wait(key_insects)
meta_effort <- occ_download_wait(key_effort)

# logging
download_log <- data.frame(
  name = c("insects", "effort"),
  key = c(key_insects, key_effort),
  doi = c(meta_insects$doi, meta_effort$doi),
  format = c("DWCA", "SIMPLE_CSV"),
  total_records = c(meta_insects$totalRecords, meta_effort$totalRecords),
  requested = c(meta_insects$created, meta_effort$created)
)
write.csv(download_log, log_file, row.names = FALSE)
print(download_log)

# download zips
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)
occ_download_get(key_insects, path = raw_dir, overwrite = FALSE)
occ_download_get(key_effort, path = raw_dir, overwrite = FALSE)

