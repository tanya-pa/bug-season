# tab 3: one species in detail w/ photo, facts, seasonal curve, & map

# ONE. UI
species_ui <- function(id, metrics) {
  ns <- NS(id)

  # sorted by display name; values = scientific names
  choices <- metrics %>% arrange(display_name)
  choices <- set_names(choices$species, choices$picker_label)

  tagList(
    div(
      class = "species-picker",
      selectizeInput(
        ns("species"),
        label = "Find a species by typing its common or scientific name",
        choices = choices,
        selected = "Danaus plexippus",
        width = "100%"
      )
    ),
    uiOutput(ns("header")),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(6, 6)),
      card(
        card_header("When should I look?"),
        div(
          role = "img",
          `aria-label` = "Seasonal activity curve for the selected species",
          girafeOutput(ns("curve"), height = "auto")
        ),
        p(class = "plot-summary", textOutput(ns("curve_summary"), inline = TRUE))
      ),
      card(
        card_header("Where should I look?"),
        checkboxInput(
          ns("map_week_only"),
          label = textOutput(ns("map_week_label"), inline = TRUE),
          value = FALSE,
          width = "100%"
        ),
        leafletOutput(ns("map"), height = "100%"),
        p(class = "plot-summary", textOutput(ns("map_summary"), inline = TRUE))
      )
    )
  )
}


# TWO. server
species_server <- function(id, metrics, phenology, records, selected_species, week) {
  moduleServer(id, function(input, output, session) {
    # another tab picked a species -> show it here
    observeEvent(selected_species(), {
      updateSelectizeInput(session, "species", selected = selected_species())
    })

    one <- reactive({
      req(input$species)
      metrics %>% filter(species == input$species)
    })

    output$header <- renderUI({
      s <- one()
      inat_link <- paste0(
        "https://www.inaturalist.org/taxa/search?q=",
        URLencode(s$species)
      )
      card(
        class = "species-header",
        layout_columns(
          col_widths = breakpoints(sm = 12, md = c(4, 8)),
          div(
            tags$img(
              src = s$photo_url,
              alt = paste("Photo of", s$display_name),
              class = "header-photo"
            ),
            div(class = "photo-credit", photo_credit(s$rights_holder, s$license))
          ),
          div(
            h2(class = "species-name", s$display_name),
            if (!is.na(s$common_name)) p(class = "card-sci fs-5", s$species),
            p(
              span(
                class = "order-badge",
                span(
                  class = "order-dot",
                  style = paste0("background:", order_colors[[as.character(s$order_group)]]),
                  `aria-hidden` = "true"
                ),
                order_labels[[as.character(s$order_group)]]
              ),
              span(class = "ms-2 text-muted", paste0(s$order, " · ", s$family))
            ),
            tags$dl(
              class = "fact-list",
              tags$dt("Season"), tags$dd(as.character(s$season)),
              tags$dt("Peak"), tags$dd(paste0(week_month_label(s$peak_week), " (week ", s$peak_week, ")")),
              tags$dt("Active period"), tags$dd(paste(week_month_label(s$flight_start), "to", week_month_label(s$flight_end))),
              tags$dt("Based on"), tags$dd(paste0(
                scales::comma(s$n_records), " records from ",
                scales::comma(s$n_observers), " observers"
              ))
            ),
            if (s$n_records <= 30) {
              p(
                class = "small text-muted",
                "Few records, so this curve is rough. Treat dates as approximate guides."
              )
            },
            tags$a(
              href = inat_link,
              target = "_blank",
              rel = "noopener",
              class = "btn btn-outline-primary btn-sm",
              "See this species on iNaturalist"
            )
          )
        )
      )
    })

    output$curve <- renderGirafe({
      s <- one()
      girafe(
        ggobj = plot_species_curve(
          filter(phenology, species == s$species),
          label = coalesce(s$common_name, s$species),
          selected_week = week()
        ),
        width_svg = 8,
        height_svg = 6.3,
        options = list(
          opts_tooltip(css = tooltip_css, use_fill = FALSE),
          opts_hover(css = "opacity:0.8;"),
          opts_selection(type = "none"),
          opts_toolbar(saveaspng = FALSE),
          opts_sizing(rescale = TRUE)
        )
      )
    })

    output$curve_summary <- renderText({
      s <- one()
      paste0(
        coalesce(s$common_name, s$species), " is usually active from ",
        week_month_label(s$flight_start), " to ", week_month_label(s$flight_end),
        ", peaking in ", week_month_label(s$peak_week), ". ",
        "The dashed line marks the week chosen in This Week. ",
        "Shaded weeks had few observers."
      )
    })

    # records for map: all, or chosen week +/- 2
    map_records <- reactive({
      pts <- records %>% filter(species == input$species)
      if (input$map_week_only) {
        gap <- abs(pts$week - week())
        pts <- pts[pmin(gap, 52 - gap) <= 2, ]
      }
      pts
    })

    output$map_week_label <- renderText({
      first_day <- week_to_date(week() - 2) - 3
      last_day <- week_to_date(week() + 2) + 3
      paste0(
        "Only show records from the chosen week ± 2 (",
        str_squish(format(first_day, "%b %e")), " – ",
        str_squish(format(last_day, "%b %e")), ")"
      )
    })

    # redraw with changes
    output$map <- renderLeaflet({
      pts <- map_records()
      map <- leaflet() %>%
        addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
        # tompkins county
        fitBounds(-76.70, 42.26, -76.23, 42.63)
      if (nrow(pts) > 0) {
        map <- map %>%
          addCircleMarkers(
            data = pts,
            lng = ~lon,
            lat = ~lat,
            radius = 6,
            stroke = TRUE,
            color = ui_colors[["text"]],
            weight = 1,
            fillColor = ui_colors[["forest"]],
            fillOpacity = 0.8,
            popup = ~ paste0(
              format(date, "%B %e, %Y"), "<br>",
              "<a href='", inat_url, "' target='_blank' rel='noopener'>View on iNaturalist</a>"
            ),
            # numbered circles to group records
            clusterOptions = markerClusterOptions()
          )
      }
      map
    })

    output$map_summary <- renderText({
      n <- nrow(map_records())
      if (n == 0) {
        "No records in these weeks."
      } else {
        paste0(
          "Map of ", scales::comma(n), " recorded locations. ",
          "Records cluster near trails and campus, where people look most."
        )
      }
    })
  })
}
