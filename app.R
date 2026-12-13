library(shiny)
library(bslib)
library(tidyverse)
library(ggiraph)
library(leaflet)


# ONE. load precomputed data
metrics <- readRDS("data/species_metrics.rds") %>%
  mutate(
    order_group = order_group(order),
    display_name = coalesce(common_name, species),
    picker_label = species_label(common_name, species)
  )
phenology <- readRDS("data/phenology_weekly.rds")
effort <- readRDS("data/effort_weekly.rds")
records <- readRDS("data/records.rds")
funnel <- readRDS("data/cleaning_funnel.rds")
download_log <- read.csv("data-raw/download_log.csv")

# about tab example
comparison_species <- "Harmonia axyridis"
comparison_label <- "Asian Lady Beetle"

# largest number of featured species in one order group for slider
max_per_order <- max(count(metrics, order_group)$n)


# TWO. UI
ui <- page_navbar(
  id = "tabs",
  title = span(span("🐞", `aria-hidden` = "true"), "Bug Season"),
  window_title = "Bug Season: The Insects of Ithaca",
  theme = bug_theme(),
  fillable = c("this_week", "clock"),
  header = tags$head(
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(HTML(
      "function hideTooltips() {
        $('body').addClass('hide-tooltips');
        $('div[class*=\"tooltip_\"]').css('opacity', 0);
      }
      $(document).on('shown.bs.tab', hideTooltips);
      $(document).on('shiny:inputchanged', function(e) {
        if (e.name === 'tabs') hideTooltips();
      });
      $(document).on('mouseover touchstart', '.girafe', function() {
        $('body').removeClass('hide-tooltips');
      });"
    ))
  ),
  nav_panel("This Week", value = "this_week", this_week_ui("this_week", current_week())),
  nav_panel("Insect Clock", value = "clock", clock_ui("clock", max_per_order)),
  nav_panel("Species", value = "species", species_ui("species", metrics)),
  nav_panel("About", value = "about", about_ui("about", download_log))
)


# THREE. server
server <- function(input, output, session) {
  # species chosen on the This week or clock tab, shown on the Species tab
  selected_species <- reactiveVal("Danaus plexippus")

  this_week <- this_week_server("this_week", metrics, phenology, effort)
  clock_pick <- clock_server("clock", metrics)
  species_server("species", metrics, phenology, records, selected_species, this_week$week)
  about_server("about", effort, phenology, funnel, comparison_species, comparison_label)

  # click card or clock bar -> open species
  open_species <- function(species) {
    selected_species(species)
    nav_select("tabs", "species")
  }
  observeEvent(this_week$picked(), open_species(this_week$picked()))
  observeEvent(clock_pick(), open_species(clock_pick()))
}

shinyApp(ui, server)
