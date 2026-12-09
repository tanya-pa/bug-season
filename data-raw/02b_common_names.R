# 02b_common_names.R
# looks up english common names for featured species from iNaturalist
# reason: GBIF download has no common names: vernacularName is empty
#
# step 1: ask iNaturalist about one of our own observations per species
# step 2: species whose observation now has a different name -> search by name
#
# run in project root after 02_clean.R (needs internet)
# re-run if featured species list changes

library(tidyverse)
library(jsonlite)


# ONE. settings
api <- "https://api.inaturalist.org/v1"
batch_size <- 200 # max observations iNaturalist returns per request
pause_s <- 1 # iNaturalist asks for at most ~1 request per second

records <- readRDS("data/records.rds")


# TWO. one observation per species
# observation id: # at end of iNaturalist url
obs_per_species <- records %>%
  arrange(species, gbifID) %>%
  distinct(species, .keep_all = TRUE) %>%
  mutate(obs_id = str_extract(inat_url, "\\d+$")) %>%
  select(species, obs_id)


# THREE. ask iNaturalist about observations (200 at a time)
batches <- split(
  obs_per_species$obs_id,
  ceiling(seq_along(obs_per_species$obs_id) / batch_size)
)

obs_taxa <- list()
for (i in seq_along(batches)) {
  url <- paste0(
    api,
    "/observations?per_page=200&id=",
    paste(batches[[i]], collapse = ",")
  )
  result <- fromJSON(url)$results
  obs_taxa[[i]] <- tibble(
    obs_id = as.character(result$id),
    inat_name = result$taxon$name,
    common_name = result$taxon$preferred_common_name
  )
  Sys.sleep(pause_s)
}
obs_taxa <- bind_rows(obs_taxa)

# only use common name if iNaturalist still uses my species name
# (observation can be re-identified, or species renamed, since GBIF)
from_obs <- obs_per_species %>%
  left_join(obs_taxa, by = "obs_id") %>%
  mutate(matched = !is.na(inat_name) & inat_name == species)


# FOUR. search by name for species that did not match
unmatched <- from_obs %>%
  filter(!matched) %>%
  pull(species)

# the search also matches old names
search_name <- function(name) {
  url <- paste0(api, "/taxa?per_page=5&q=", URLencode(name))
  result <- fromJSON(url)$results
  Sys.sleep(pause_s)
  if (length(result) == 0 || is.null(result$preferred_common_name)) {
    return(NA_character_)
  }
  # keep only species whose name (old or current) is exactly mine
  exact <- result$rank == "species" & result$matched_term == name
  if (!any(exact)) {
    return(NA_character_)
  }
  result$preferred_common_name[exact][1]
}

from_search <- tibble(
  species = unmatched,
  common_name = map_chr(unmatched, search_name)
)


# FIVE. combine and save
common_names <- from_obs %>%
  filter(matched) %>%
  select(species, common_name) %>%
  bind_rows(from_search) %>%
  arrange(species)

cat(
  "species with a common name:",
  sum(!is.na(common_names$common_name)),
  "of",
  nrow(common_names),
  "\n",
  "found by searching the name:",
  sum(!is.na(from_search$common_name)),
  "of",
  length(unmatched),
  "\n"
)
saveRDS(common_names, "data/common_names.rds")
