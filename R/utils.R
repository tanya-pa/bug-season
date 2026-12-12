# shared helpers: colors, font, theme, week helpers, labels
# used by app modules, plots.R, & report


# ONE. colors

# interface colors (earthy)
ui_colors <- c(
  bg = "#F7F1E3", # cream background
  card = "#FFFCF5", # off-white cards
  tan = "#E8DCC0", # borders
  text = "#2E2A21", # dark brown-black text
  muted = "#5E5545", # secondary text
  forest = "#35603F", # primary: buttons, links, curves
  moss = "#5B7A3A", # decoration
  terracotta = "#A4482A", # "today" marker and warnings
  bark = "#6B4F2E" # headings
)

# order colors: okabe-ito (colorblind-safe) for top 7 orders + gray for other
order_levels <- c(
  "Lepidoptera",
  "Coleoptera",
  "Hymenoptera",
  "Hemiptera",
  "Diptera",
  "Odonata",
  "Orthoptera",
  "Other"
)

order_colors <- c(
  Lepidoptera = "#E69F00", # orange
  Coleoptera = "#0072B2", # blue
  Hymenoptera = "#F0E442", # yellow (bees!)
  Hemiptera = "#CC79A7", # reddish purple
  Diptera = "#56B4E9", # sky blue
  Odonata = "#009E73", # bluish green
  Orthoptera = "#D55E00", # vermillion
  Other = "#999999" # gray
)

# plain-english names for new naturalists :)
order_labels <- c(
  Lepidoptera = "Butterflies & moths",
  Coleoptera = "Beetles",
  Hymenoptera = "Bees, wasps & ants",
  Hemiptera = "True bugs",
  Diptera = "Flies",
  Odonata = "Dragonflies & damselflies",
  Orthoptera = "Grasshoppers & crickets",
  Other = "Other insects"
)

# group orders outside the top 7 as "Other"
order_group <- function(order) {
  group <- if_else(order %in% order_levels, order, "Other")
  factor(group, levels = order_levels)
}


# TWO. font
app_font <- "Atkinson Hyperlegible"
systemfonts::register_font(
  name = app_font,
  plain = "www/fonts/AtkinsonHyperlegible-Regular.ttf",
  bold = "www/fonts/AtkinsonHyperlegible-Bold.ttf"
)


# THREE. app theme (bslib)
bug_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = ui_colors[["bg"]],
    fg = ui_colors[["text"]],
    primary = ui_colors[["forest"]],
    secondary = ui_colors[["bark"]],
    success = ui_colors[["moss"]],
    warning = ui_colors[["terracotta"]],
    base_font = app_font,
    heading_font = app_font,
    font_scale = 1.05,
    "border-radius" = "0.9rem",
    "card-bg" = ui_colors[["card"]],
    "card-border-color" = ui_colors[["tan"]],
    "navbar-bg" = ui_colors[["forest"]]
  )
}


# FOUR. ggplot theme
theme_bug <- function(base_size = 14) {
  theme_minimal(base_size = base_size, base_family = app_font) +
    theme(
      plot.background = element_rect(fill = ui_colors[["card"]], color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = ui_colors[["tan"]], linewidth = 0.4),
      text = element_text(color = ui_colors[["text"]]),
      axis.text = element_text(color = ui_colors[["muted"]]),
      plot.title = element_text(face = "bold", color = ui_colors[["bark"]]),
      plot.title.position = "plot",
      legend.position = "top"
    )
}


# FIVE. weeks
# ISO weeks 1-52 (week 53 into 52), pooled over years
current_week <- function() {
  min(lubridate::isoweek(Sys.Date()), 52)
}

week_to_date <- function(week) {
  as.Date("2025-01-02") + 7 * (week - 1)
}

date_to_week <- function(date) {
  pmin(lubridate::isoweek(date), 52)
}

week_range_label <- function(week) {
  monday <- week_to_date(week) - 3
  paste(format(monday, "%b %e"), "–", format(monday + 6, "%b %e")) %>%
    str_squish()
}

# ex. "early June", "mid June", "late June"
week_month_label <- function(week) {
  date <- week_to_date(week)
  part <- case_when(
    lubridate::day(date) <= 10 ~ "early",
    lubridate::day(date) <= 20 ~ "mid",
    TRUE ~ "late"
  )
  paste(part, format(date, "%B"))
}

# week each month starts in for month labels on plot axes
month_breaks <- tibble::tibble(
  month = month.abb,
  week = date_to_week(as.Date(paste0("2025-", 1:12, "-01")))
)


# SIX. labels

# ex. "Monarch (Danaus plexippus)", or scientific name if no common
species_label <- function(common_name, species) {
  if_else(is.na(common_name), species, paste0(common_name, " (", species, ")"))
}

photo_credit <- function(rights_holder, license) {
  paste0("© ", rights_holder, ", ", license, ", via iNaturalist")
}


# SEVEN. tooltip styles for interactive plots
tooltip_css <- paste0(
  "background:", ui_colors[["card"]], ";",
  "color:", ui_colors[["text"]], ";",
  "border:1px solid ", ui_colors[["bark"]], ";",
  "border-radius:8px;padding:6px 10px;",
  "font-family:'Atkinson Hyperlegible',sans-serif;font-size:14px;"
)
