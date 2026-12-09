# 03_phenology.R
# effort-adjusted phenology. answers -> when is each featured species active?
#
# effort: E_w = observer-days in week w (all taxa, years pooled)
# rate: r_sw = records of species s in week w / E_w
# smoothed (circular 3-week average), then scaled so each species peaks at 1
# metrics per species: peak week, flight period, season, records, observers
#
# run in project root after 02_clean.R & 02b_common_names.R

library(tidyverse)


# ONE. settings
out_dir <- "data"

low_effort_quantile <- 0.10 # weeks below this share of effort are classified "low effort"
flight_quantiles <- c(0.10, 0.90) # flight period = middle 80% of activity

records <- readRDS("data/records.rds")
effort_daily <- readRDS("data/effort_daily.rds")
species_photos <- readRDS("data/species_photos.rds")
common_names <- readRDS("data/common_names.rds")


# TWO. observer effort per week
# effort_daily has observers per day, so summing over a week's days
# gives observer-days (one person out on 3 days counts 3 x)
effort_weekly <- effort_daily %>%
  mutate(week = pmin(isoweek(date), 52)) %>%
  group_by(week) %>%
  summarise(effort = sum(n_observers)) %>%
  # to ensure all 52 weeks exist
  complete(week = 1:52, fill = list(effort = 0))

low_effort_cutoff <- quantile(effort_weekly$effort, low_effort_quantile)
effort_weekly <- effort_weekly %>%
  mutate(low_effort = effort < low_effort_cutoff)

print(effort_weekly, n = 52)


# THREE. weekly detection rate per species
phenology_weekly <- records %>%
  count(species, week, name = "n_records") %>%
  # weeks with no records get 0, so every species has all 52 weeks
  complete(species, week = 1:52, fill = list(n_records = 0)) %>%
  left_join(effort_weekly, by = "week") %>%
  mutate(rate = if_else(effort > 0, n_records / effort, 0))


# FOUR. smoothing (circular 3-week moving average)
# ex. week 1's neighbours are week 52 and week 2, week 52's are 51 and 1
phenology_weekly <- phenology_weekly %>%
  group_by(species) %>%
  arrange(week, .by_group = TRUE) %>%
  mutate(
    rate_before = lag(rate, default = last(rate)),
    rate_after = lead(rate, default = first(rate)),
    rate_smooth = (rate_before + rate + rate_after) / 3,
    # scaled so each species' peak = 1 (shapes comparable across species)
    rate_norm = rate_smooth / max(rate_smooth)
  ) %>%
  ungroup() %>%
  select(species, week, n_records, rate, rate_smooth, rate_norm, low_effort)


# FIVE. per-species metrics
# peak week = week with highest smoothed rate (first one if tied)
# low-effort weeks skipped: dividing by tiny winter effort leds to 2-3 records outweigh summer sightings
peaks <- phenology_weekly %>%
  filter(!low_effort) %>%
  group_by(species) %>%
  slice_max(rate_smooth, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(species, peak_week = week)

# flight period = weighted 10th and 90th percentile of week
# each record weighted by 1 / E_w, so week's total weight = n_sw / E_w = r_sw
# walk through weeks 1 to 52 adding up the share of the year's activity
# flight starts when it passes 10% and ends when it passes 90%
flight <- phenology_weekly %>%
  group_by(species) %>%
  arrange(week, .by_group = TRUE) %>%
  mutate(activity_share = cumsum(rate) / sum(rate)) %>%
  summarise(
    flight_start = min(week[activity_share >= flight_quantiles[1]]),
    flight_end = min(week[activity_share >= flight_quantiles[2]])
  )

# record and observer counts (unweighted)
counts <- records %>%
  group_by(species, order, family) %>%
  summarise(
    n_records = n(),
    n_observers = n_distinct(recordedBy),
    .groups = "drop"
  )

species_metrics <- counts %>%
  left_join(peaks, by = "species") %>%
  left_join(flight, by = "species") %>%
  mutate(
    season = case_when(
      peak_week <= 17 ~ "Early spring",
      peak_week <= 25 ~ "Early summer",
      peak_week <= 33 ~ "Midsummer",
      TRUE ~ "Late season"
    ),
    season = factor(
      season,
      levels = c("Early spring", "Early summer", "Midsummer", "Late season")
    )
  ) %>%
  left_join(common_names, by = "species") %>%
  left_join(species_photos, by = "species") %>%
  arrange(peak_week, species)


# SIX. checks
print(count(species_metrics, season))
cat(
  "species with flight period > 26 weeks:",
  sum(species_metrics$flight_end - species_metrics$flight_start > 26),
  "\n"
)


# SEVEN. save!
saveRDS(effort_weekly, file.path(out_dir, "effort_weekly.rds"))
saveRDS(phenology_weekly, file.path(out_dir, "phenology_weekly.rds"))
saveRDS(species_metrics, file.path(out_dir, "species_metrics.rds"))
