# tab 4
# about purpose, data, method, cleaning, limitations, citations


# ONE. UI
about_ui <- function(id, download_log, comparison_label) {
  ns <- NS(id)
  doi_link <- function(doi) {
    tags$a(href = paste0("https://doi.org/", doi), target = "_blank", rel = "noopener", doi)
  }
  insects_doi <- download_log$doi[download_log$name == "insects"]
  effort_doi <- download_log$doi[download_log$name == "effort"]

  div(
    class = "about-page",

    h2("What is Bug Season?"),
    p(
      "Field guides tell you ", em("what"), " insects live around Ithaca, but not ",
      em("when"), " in the year to look for them. Bug Season is a tool for hikers, gardeners, teachers and ",
      "new naturalists who want to know what bugs they could find in the area this week, and where."
    ),
    p(
      "It uses iNaturalist research-grade observations from Tompkins County, NY. ",
      "Curves are adjusted for how many people were out observing."
    ),

    h2("Observer Adjustment"),
    layout_columns(
      col_widths = 12,
      card(
        plotOutput(ns("effort"), height = 380),
        p(class = "plot-summary", textOutput(ns("effort_summary"), inline = TRUE))
      ),
      card(
        plotOutput(ns("comparison"), height = 380),
        p(class = "plot-summary", textOutput(ns("comparison_summary"), inline = TRUE))
      )
    ),
    tags$ol(
      tags$li(
        strong("Effort: "),
        "for each week of the year, count observer-days: the number of people who ",
        "posted any species (plant, bird, insect, etc.) on each day, added up over the week and over 2010–2026."
      ),
      tags$li(
        strong("Activity: "),
        "divide each species' records in a week by that week's effort, then smooth over 3 weeks."
      ),
      tags$li(
        strong("Curve: "),
        "scale so each species' busiest week = 1. The peak week is a species' highest point, ",
        "and the active period is the middle 80% of its activity. ",
        "We say active, not flight, period because records include every life stage ",
        "(caterpillars, larvae, cocoons, galls) and insects that rarely fly, like worker ants. ",
        "It means the weeks when a species is most often found."
      ),
      tags$li(
        strong("Few observers: "),
        "the 10% of weeks with the lowest effort (midwinter) are shaded, because ",
        "a missing insect during this time may signify nobody was looking for it, instead of it simply not being there."
      )
    ),

    h2("Data Cleaning"),
    card(
      plotOutput(ns("funnel"), height = 340),
      p(class = "plot-summary", textOutput(ns("funnel_summary"), inline = TRUE))
    ),
    p(
      "Records keep only species-level IDs (subspecies count towards their species), full dates, ",
      "locations precise to 1 km, and years from 2010 onward. If one person posted the same ",
      "species several times on one day, it will also count once. A species is ", em("featured"),
      " once it has at least 25 records."
    ),

    h2("Limitations"),
    tags$ul(
      tags$li("The adjustment method assumes people look equally hard for every kind of insect. In actuality, they don't: large, photogenic insects (butterflies, dragonflies) are over-represented, while tiny flies and wasps are under-represented."),
      tags$li("Records cluster near trails, roads, and campus, so the map equally reflects where people look."),
      tags$li("Identifications can be wrong, even at research grade."),
      tags$li("All years are pooled, users cannot look at changes over years."),
      tags$li("2010–2016 have very few records, so the curves mostly reflect 2017–2026."),
    ),

    h2("Data & Credits"),
    tags$ul(
      tags$li(
        "Insect records: GBIF.org (7 December 2026) GBIF Occurrence Download ",
        doi_link(insects_doi)
      ),
      tags$li(
        "Observer effort (all species): GBIF.org (7 December 2026) GBIF Occurrence Download ",
        doi_link(effort_doi)
      ),
      tags$li(
        "Photos and common names from iNaturalist. Only photos licensed CC0, CC BY or CC BY-NC shown, all credited to photographer."
      ),
      tags$li("Font: Atkinson Hyperlegible by the Braille Institute (SIL Open Font License)."),
      tags$li(
        "Code: ",
        tags$a(
          href = "https://github.coecis.cornell.edu/info3312-fa26/proj-03-tp389",
          target = "_blank",
          rel = "noopener",
          "GitHub repository"
        )
      )
    )
  )
}


# TWO. server
about_server <- function(id, effort, phenology, funnel, comparison_species, comparison_label) {
  moduleServer(id, function(input, output, session) {
    plot_width <- function(name) {
      function() {
        shown_width <- session$clientData[[paste0("output_", session$ns(name), "_width")]]
        max(shown_width, 750)
      }
    }

    output$effort <- renderPlot(
      plot_effort(effort),
      width = plot_width("effort"),
      height = 380,
      alt = "Bar chart of observer-days per week, pooled from 2010 to 2026. Effort is low in winter, rises through spring with a jump in late April, and peaks in late August."
    )
    output$effort_summary <- renderText({
      paste0(
        "More people post observations in summer than in winter, with a jump during ",
        "the City Nature Challenge in late April. Raw insect counts follow this pattern."
      )
    })

    output$comparison <- renderPlot(
      plot_raw_vs_adjusted(phenology, comparison_species, comparison_label),
      width = plot_width("comparison"),
      height = 380,
      alt = paste(
        "Two curves for the", comparison_label,
        ": raw record counts on top and observer-adjusted activity below."
      )
    )
    output$comparison_summary <- renderText({
      one <- phenology %>% filter(species == comparison_species)
      raw_peak <- one$week[which.max(one$n_records)]
      adj_peak <- one$week[which.max(one$rate_smooth)]
      paste0(
        "Raw counts of the ", comparison_label, " peak in ", week_month_label(raw_peak),
        ", when lots of people are outside and observing. Adjusted for observers, its activity actually peaks in ",
        week_month_label(adj_peak), ", when it gathers on houses to overwinter."
      )
    })

    output$funnel <- renderPlot(
      plot_funnel(funnel),
      width = plot_width("funnel"),
      height = 340,
      alt = "Bar chart of record counts after each cleaning step. It starts about 68,000 downloaded records to about 38,000 used in the end after cleaning."
    )
    output$funnel_summary <- renderText({
      paste0(
        "Of ", scales::comma(first(funnel$n_records)), " downloaded insect records, ",
        scales::comma(last(funnel$n_records)), " are used. ",
        "The largests cuts came from are rarely seen species and imprecise locations."
      )
    })
  })
}
