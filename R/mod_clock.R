# tab 2: insect clock
# flight periods w/ radial & linear views 

# ONE. UI
clock_ui <- function(id, max_per_order) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      open = list(desktop = "open", mobile = "always-above"),
      class = "clock-sidebar",
      title = "Clock Settings",
      radioButtons(
        ns("view"),
        label = "View",
        choiceNames = c(
          "Radial (circular year)",
          "Linear (timeline)"
        ),
        choiceValues = c("radial", "linear"),
        selected = "radial"
      ),
      sliderInput(
        ns("top_n"),
        label = tagList(
          "Species shown per group",
          span(class = "label-note", "Most recorded first")
        ),
        min = 3,
        max = max_per_order,
        value = 10,
        step = 1
      ),
      order_checkboxes(ns("orders"))
    ),
    card(
      card_header(textOutput(ns("title"), inline = TRUE)),
      div(
        role = "img",
        `aria-label` = "Insect clock. Bars show when each species is active, colored by insect group. Use the Species tab for a keyboard-friendly list.",
        girafeOutput(ns("clock"), height = "auto")
      ),
      div(
        class = "clock-notes",
        p(class = "plot-summary", textOutput(ns("summary"), inline = TRUE)),
        p(class = "text-muted small", textOutput(ns("hidden"), inline = TRUE))
      ),
      p(
        class = "text-muted small",
        "Each bar goes from the start to the end of a species' active period (the middle 80% of its activity).",
        "The white dot is its peak week and the red line is today.",
        "Hover for details, or select a bar to open the information for that species."
      )
    )
  )
}


# TWO. server
clock_server <- function(id, metrics) {
  moduleServer(id, function(input, output, session) {
    # top N species per order group, by number of records
    shown <- reactive({
      metrics %>%
        filter(order_group %in% input$orders) %>%
        group_by(order_group) %>%
        slice_max(n_records, n = input$top_n, with_ties = FALSE) %>%
        ungroup()
    })

    output$title <- renderText({
      busiest <- shown() %>%
        count(month = format(week_to_date(peak_week), "%B"), sort = TRUE) %>%
        slice(1)
      paste0("Most insects peak in ", busiest$month)
    })

    output$clock <- renderGirafe({
      req(nrow(shown()) > 0)
      height <- if (input$view == "radial") 8.5 else 1.2 + nrow(shown()) * 0.19
      girafe(
        ggobj = plot_clock(shown(), view = input$view),
        width_svg = 9,
        height_svg = height,
        bg = ui_colors[["card"]],
        options = list(
          opts_tooltip(css = tooltip_css, use_fill = FALSE),
          opts_hover(css = "stroke-width:1.5px;stroke:#2E2A21;"),
          opts_selection(type = "single", only_shiny = TRUE),
          opts_toolbar(saveaspng = FALSE),
          opts_sizing(rescale = TRUE)
        )
      )
    })

    output$summary <- renderText({
      today <- current_week()
      active <- shown() %>%
        filter(flight_start <= today, flight_end >= today)
      paste0(
        "Showing ", nrow(shown()), " species. ",
        nrow(active), " of them are usually active this week (week ", today, ")."
      )
    })

    output$hidden <- renderText({
      total <- sum(metrics$order_group %in% input$orders)
      hidden <- total - nrow(shown())
      if (hidden > 0) {
        paste0(
          hidden,
          " less-recorded species are hidden. ",
          "Raise the slider to show more, or find any species in the Species tab."
        )
      } else {
        "All featured species in these groups are shown."
      }
    })

    # select species
    picked <- reactiveVal(NULL)
    observeEvent(input$clock_selected, {
      req(length(input$clock_selected) == 1)
      picked(input$clock_selected)
      session$sendCustomMessage(
        type = paste0(session$ns("clock"), "_set"),
        message = character(0)
      )
    })

    picked
  })
}
