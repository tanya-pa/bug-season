# 🐞 Bug Season

Bug season is a Shiny app that shows which insects are active around Ithaca, NY (Tompkins County) in each week of the year. Created for INFO 3312, Project 03.

**App Link:** https://tanyapaul-bug-season.share.connect.posit.cloud/

## Purpose

Most field guides would tell you *what* insects live here, but not *when* specifically in the year to look for them. Bug Season answers both "what could I find this week?" and "where can I find it?", encouraging local hikers, gardeners, teachers and new naturalists to explore Ithaca's insects on their own throughout the year.

The app has 4 tabs:

- This week: insects most likely to be found in a chosen week

- Insect clock: every featured species' flight period on one chart

- Species: details on one species, with its seasonal curve + a map

- About data: method, cleaning steps, and limitations

## Data

All data are iNaturalist research-grade observations from Tompkins County, NY, downloaded through [GBIF](https://www.gbif.org) on December, 7th 2026.

| Download | Contents | Count | DOI |
|------------------|------------------|------------------|------------------|
| Insects | Class Insecta, with photos | 67,996 | [10.15468/dl.4cjc59](https://doi.org/10.15468/dl.4cjc59) |
| Observer Effort | All taxa | 177,124 | [10.15468/dl.y8bqsf](https://doi.org/10.15468/dl.y8bqsf) |

**Citations**:

- GBIF.org (December, 7th 2026) GBIF Occurrence Download https://doi.org/10.15468/dl.4cjc59

- GBIF.org (December, 7th 2026) GBIF Occurrence Download https://doi.org/10.15468/dl.y8bqsf

After cleaning, the app uses 37,885 records of 516 featured species (those with at least 25 records), from 2010 - 2026. Photos are shown only if they are licensed CC0, CC BY or CC BY-NC. All are credited to their rights holder.

### Files in `data/`

| File | Contents |
|------|----------|
| `records.rds` | Cleaned insect records for featured species: one row per observer, species and date |
| `species_photos.rds` | One photo per featured species, with license & rights holder |
| `common_names.rds` | English common name per featured species, from iNaturalist (blank if none) |
| `rarely_seen.rds` | Species with fewer than 25 records, with their counts |
| `effort_daily.rds` | Number of observers per day, across all taxa |
| `cleaning_funnel.rds` | Row count after each cleaning step |
| `cleaning_checks.rds` | Records by year and order, and top 10 observers' share |
| `effort_weekly.rds` | Observer-days per week (all taxa, years pooled), low-effort weeks flagged |
| `phenology_weekly.rds` | Featured species' weekly records, effort-adjusted rate, smoothed rate, scaled curve |
| `species_metrics.rds` | One row per featured species: peak week, flight period, season, counts, common name and photo |

## How to Reproduce

You will need R 4.6 and a free [GBIF account](https://www.gbif.org/user/profile).

1.  Clone the repo

2.  Install the packages:

    ``` r
    renv::restore()
    ```

3.  Add your GBIF credentials to `~/.Renviron`, then restart R:

    ```         
    GBIF_USER=your_username
    GBIF_PWD=your_password
    GBIF_EMAIL=your_email
    ```

Steps 4 - 7 are only needed to rebuild `data/` from scratch. The processed files are committed.

4.  Get raw data:

    ``` r
    source("data-raw/01_download.R")
    ```

    Because `data-raw/download_log.csv` is committed, this fetches the same two downloads cited above. To request fresh downloads with new DOIs, delete this file first.

5.  Clean data:

    ``` r
    source("data-raw/02_clean.R")
    ```

6.  Look up common names (calls iNaturalist API):

    ``` r
    source("data-raw/02b_common_names.R")
    ```

7.  Compute effort-adjusted phenology and species metrics:

    ``` r
    source("data-raw/03_phenology.R")
    ```

8.  Run the app:

    ``` r
    shiny::runApp()
    ```

## Credits

- Font: [Atkinson Hyperlegible](https://www.brailleinstitute.org/freefont/) by the Braille Institute
- Map tiles: Esri World Gray Canvas, through {leaflet}
- Order colors: Okabe-Ito palette