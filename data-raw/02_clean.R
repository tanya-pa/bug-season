# 02_clean.R
# cleans two GBIF downloads and saves small .rds files in data/
#
# insects: filter step by step, counting rows after each step (cleaning funnel)
# photos: one openly licensed photo per featured species
# effort: number of observers per day across all taxa (used in 03_phenology.R)
#
# run in project root after 01_download.R

library(tidyverse)


# ONE. settings
raw_dir <- "data-raw/raw"
out_dir <- "data"

# zip files named after download keys saved by 01_download.R
download_log <- read.csv("data-raw/download_log.csv")
key_insects <- download_log$key[download_log$name == "insects"]
key_effort <- download_log$key[download_log$name == "effort"]
zip_insects <- file.path(raw_dir, paste0(key_insects, ".zip"))
zip_effort <- file.path(raw_dir, paste0(key_effort, ".zip"))

max_uncertainty_m <- 1000 # drop records located less precisely than 1 km
first_year <- 2010 # earlier years too sparse (accordig to by-year count)
min_records <- 25 # species needs this many records to be featured

# photo licenses w/ labels to display
allowed_licenses <- c(
  "http://creativecommons.org/publicdomain/zero/1.0/" = "CC0",
  "http://creativecommons.org/licenses/by/4.0/" = "CC BY 4.0",
  "http://creativecommons.org/licenses/by-nc/4.0/" = "CC BY-NC 4.0"
)


# TWO. read insect records
insects_raw <- read_tsv(
  unz(zip_insects, "occurrence.txt"),
  quote = "",
  col_types = cols(.default = col_character()),
  col_select = c(
    gbifID,
    recordedBy,
    eventDate,
    decimalLatitude,
    decimalLongitude,
    coordinateUncertaintyInMeters,
    taxonRank,
    species,
    order,
    family,
    references
  )
)

insects <- insects_raw %>%
  mutate(
    # eventDate format "2020-05-25T09:00"
    # partial date ("2020-05") fails to parse, becomes NA
    date = ymd(str_sub(eventDate, 1, 10), quiet = TRUE),
    # date range ("2020-05-01/2020-05-03") not a single day either
    date = if_else(str_detect(eventDate, "/"), NA_Date_, date),
    uncertainty_m = as.numeric(coordinateUncertaintyInMeters),
    lat = as.numeric(decimalLatitude),
    lon = as.numeric(decimalLongitude)
  ) %>%
  arrange(gbifID)


# THREE. cleaning (save steps in funnel)

# step 1. identified to species (drop genus-level & above)
# subspecies: species column already has species name, so counted under species (ex. monarch, white admiral)
step1 <- insects %>%
  filter(taxonRank %in% c("SPECIES", "SUBSPECIES"))

# step 2. full date
step2 <- step1 %>%
  filter(!is.na(date))

# step 3. location precise to 1 km (count missing uncertainty)
step3 <- step2 %>%
  filter(is.na(uncertainty_m) | uncertainty_m <= max_uncertainty_m)
n_uncertainty_missing <- sum(is.na(step3$uncertainty_m))

# step 4. no exact duplicates
step4 <- step3 %>%
  distinct(gbifID, .keep_all = TRUE)

# step 5. one record per observer x species x date
step5 <- step4 %>%
  distinct(recordedBy, species, date, .keep_all = TRUE)

# records per year
by_year <- step5 %>%
  count(year = year(date), name = "n_records")
print(by_year, n = Inf)

# step 6. first_year onward
step6 <- step5 %>%
  filter(year(date) >= first_year)

# step 7. featured species
species_counts <- step6 %>%
  count(species, order, family, name = "n_records", sort = TRUE)

featured_species <- species_counts %>%
  filter(n_records >= min_records)

rarely_seen <- species_counts %>%
  filter(n_records < min_records)

step7 <- step6 %>%
  filter(species %in% featured_species$species)


# FOUR. cleaning funnel
cleaning_funnel <- tibble(
  step = c(
    "downloaded from GBIF",
    "identified to species (or subspecies)",
    "has a full date",
    "location precise to 1 km",
    "exact duplicates removed",
    "one per observer, species and date",
    paste(first_year, "onward"),
    paste("featured species (", min_records, "+ records)", sep = "")
  ),
  n_records = c(
    nrow(insects),
    nrow(step1),
    nrow(step2),
    nrow(step3),
    nrow(step4),
    nrow(step5),
    nrow(step6),
    nrow(step7)
  )
) %>%
  mutate(n_dropped = lag(n_records) - n_records)
print(cleaning_funnel)


# FIVE. checks

# 1. do a few observers supply most of the records?
by_observer <- step6 %>%
  count(recordedBy, name = "n_records", sort = TRUE)
top10_share <- sum(head(by_observer$n_records, 10)) / sum(by_observer$n_records)

by_order <- step6 %>%
  count(order, name = "n_records", sort = TRUE)

cleaning_checks <- list(
  by_year = by_year,
  by_order = by_order,
  top10_observer_share = top10_share,
  n_observers = nrow(by_observer),
  n_species = nrow(species_counts),
  n_featured_species = nrow(featured_species),
  n_uncertainty_missing = n_uncertainty_missing
)
print(by_order)
cat("top 10 observers' share of records:", round(top10_share, 3), "\n")
cat("species:", nrow(species_counts), " featured:", nrow(featured_species), "\n")


# SIX. final insect records
records <- step7 %>%
  mutate(
    year = year(date),
    # ISO week; week 53 goes into 52 so every year has same 52 weeks
    week = pmin(isoweek(date), 52)
  ) %>%
  select(
    gbifID,
    species,
    order,
    family,
    date,
    year,
    week,
    lat,
    lon,
    recordedBy,
    inat_url = references
  )


# SEVEN. photos (one / featured species)

photos_raw <- read_tsv(
  unz(zip_insects, "multimedia.txt"),
  quote = "",
  col_types = cols(.default = col_character()),
  col_select = c(gbifID, type, identifier, license, rightsHolder)
)

species_photos <- photos_raw %>%
  filter(type == "StillImage", license %in% names(allowed_licenses)) %>%
  distinct(gbifID, .keep_all = TRUE) %>%
  inner_join(select(records, gbifID, species, date), by = "gbifID") %>%
  # get most recent photo per species (ties broken by gbifID)
  arrange(species, desc(date), gbifID) %>%
  distinct(species, .keep_all = TRUE) %>%
  mutate(
    # "medium" size for speed
    photo_url = str_replace(identifier, "/original\\.", "/medium."),
    license = unname(allowed_licenses[license])
  ) %>%
  select(species, photo_url, license, rights_holder = rightsHolder)

cat(
  "featured species with a usable photo:",
  nrow(species_photos),
  "of",
  nrow(featured_species),
  "\n"
)


# EIGHT. observer effort (all taxa)

effort_raw <- read_tsv(
  unz(zip_effort, paste0(key_effort, ".csv")),
  quote = "",
  col_types = cols(.default = col_character()),
  col_select = c(recordedBy, eventDate)
)

# same date / year cleaning as insects
# store as observers per day (no names or individals)
effort_daily <- effort_raw %>%
  mutate(
    date = ymd(str_sub(eventDate, 1, 10), quiet = TRUE),
    date = if_else(str_detect(eventDate, "/"), NA_Date_, date)
  ) %>%
  filter(!is.na(date), year(date) >= first_year) %>%
  distinct(recordedBy, date) %>%
  count(date, name = "n_observers")


# NINE. save!
dir.create(out_dir, showWarnings = FALSE)
saveRDS(cleaning_funnel, file.path(out_dir, "cleaning_funnel.rds"))
saveRDS(cleaning_checks, file.path(out_dir, "cleaning_checks.rds"))
saveRDS(records, file.path(out_dir, "records.rds"))
saveRDS(rarely_seen, file.path(out_dir, "rarely_seen.rds"))
saveRDS(species_photos, file.path(out_dir, "species_photos.rds"))
saveRDS(effort_daily, file.path(out_dir, "effort_daily.rds"))
