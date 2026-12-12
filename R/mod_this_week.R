# tab 1
# filter on week & order, shows cards for the top 12 species that week

# ONE. UI
this_week_ui <- function(id, default_week) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      open = list(desktop = "open", mobile = "always-above"),
      class = "this-week-sidebar",
      title = "Choose Week",
      div(
        class = "week-slider",
        sliderInput(
          ns("date"),
          label = "Week of year",
          min = week_to_date(1),
          max = week_to_date(52),
          value = week_to_date(default_week),
          step = 7,
          timeFormat = "%b %d",
          ticks = TRUE
        )
      ),
      div(class = "week-range", textOutput(ns("week_text"))),
      order_checkboxes(ns("orders"))
    ),
    uiOutput(ns("summary")),
    uiOutput(ns("cards"))
  )
}
order_checkboxes <- function(input_id) {
  checkboxGroupInput(
    input_id,
    label = "Insect Groups",
    choiceNames = map(order_levels, function(o) {
      tagList(
        span(
          class = "order-dot",
          style = paste0("background:", order_colors[[o]]),
          `aria-hidden` = "true"
        ),
        order_labels[[o]]
      )
    }),
    choiceValues = order_levels,
    selected = order_levels
  )
}


# TWO. server
this_week_server <- function(id, metrics, phenology, effort) {
  moduleServer(id, function(input, output, session) {
    week <- reactive(date_to_week(input$date))

    output$week_text <- renderText({
      paste0("Week ", week(), ": ", week_range_label(week()))
    })

    this_week <- reactive({
      phenology %>%
        filter(week == week()) %>%
        inner_join(metrics, by = "species") %>%
        filter(order_group %in% input$orders, rate_smooth > 0) %>%
        arrange(desc(rate_smooth))
    })

    output$summary <- renderUI({
      # species at peak = peak week within 1 week of this week 
      gap <- abs(metrics$peak_week - week())
      at_peak <- metrics %>%
        filter(pmin(gap, 52 - gap) <= 1, order_group %in% input$orders)

      if (nrow(at_peak) == 0) {
        sentence <- "No featured species are at their peak this week, but these are still around."
      } else {
        top_groups <- at_peak %>%
          count(order_group, sort = TRUE) %>%
          head(2) %>%
          pull(order_group) %>%
          as.character()
        sentence <- paste0(
          "This week is peak season for ",
          nrow(at_peak),
          " species, mostly ",
          str_to_lower(paste(order_labels[top_groups], collapse = " and ")),
          "."
        )
      }

      low <- effort$low_effort[effort$week == week()]
      tagList(
        h2(class = "week-heading", paste(" 🐛 Here's what bugs are out in", week_month_label(week()))),
        p(class = "lead", sentence),
        if (low) {
          div(
            class = "alert alert-warning",
            role = "status",
            strong("! Few observers this week. "),
            "Not many people post insects in midwinter, so this list is less reliable"
          )
        }
      )
    })

    output$cards <- renderUI({
      top <- head(this_week(), 12)

      if (nrow(top) == 0) {
        return(p("No records available for the chosen groups this week. Try adding more groups."))
      }

      # 52 week curve
      curves <- phenology %>%
        filter(species %in% top$species) %>%
        arrange(week)

      cards <- map(seq_len(nrow(top)), function(i) {
        s <- top[i, ]
        curve <- curves$rate_norm[curves$species == s$species]
        species_card(s, curve, week(), session$ns("picked"))
      })

      tagList(
        p(
          class = "text-muted small",
          "The species most often seen this week, adjusted for how many people were out looking for them. Select a card to see that species in detail."
        ),
        layout_column_wrap(width = "230px", gap = "1rem", !!!cards)
      )
    })
    list(
      week = week,
      picked = reactive(input$picked)
    )
  })
}


# THREE. one species card
species_card <- function(s, curve, week, input_id) {
  tags$button(
    type = "button",
    class = "species-card",
    onclick = sprintf(
      "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
      input_id,
      s$species
    ),
    `aria-label` = paste("See details for", s$display_name),
    tags$img(
      src = s$photo_url,
      alt = paste("Photo of", s$display_name),
      loading = "lazy",
      class = "card-photo"
    ),
    span(class = "photo-credit", photo_credit(s$rights_holder, s$license)),
    span(class = "card-body-text",
      span(class = "card-name", s$display_name),
      if (!is.na(s$common_name)) span(class = "card-sci", s$species),
      span(
        class = "order-badge",
        span(
          class = "order-dot",
          style = paste0("background:", order_colors[[as.character(s$order_group)]]),
          `aria-hidden` = "true"
        ),
        order_labels[[as.character(s$order_group)]]
      ),
      sparkline_svg(curve, week, order_colors[[as.character(s$order_group)]]),
      span(class = "card-peak", paste("Peaks in", week_month_label(s$peak_week)))
    )
  )
}
