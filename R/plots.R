# plots used by app modules and analysis figures

# ONE. observer effort through the year
plot_effort <- function(effort_weekly) {
  peak <- effort_weekly %>% slice_max(effort, n = 1)
  ratio <- round(peak$effort / min(effort_weekly$effort))

  ggplot(effort_weekly, aes(x = week, y = effort)) +
    geom_col(
      aes(fill = low_effort),
      width = 0.85,
      color = ui_colors[["text"]],
      linewidth = 0.15
    ) +
    scale_fill_manual(
      values = c(`FALSE` = ui_colors[["forest"]], `TRUE` = ui_colors[["tan"]]),
      labels = c(`FALSE` = "Typical week", `TRUE` = "Few observers"),
      name = NULL
    ) +
    # late-April City Nature Challenge (week 18) jump
    annotate(
      "text",
      x = 18,
      y = effort_weekly$effort[effort_weekly$week == 18] + 120,
      label = "City Nature\nChallenge",
      family = app_font,
      size = 3.6,
      lineheight = 0.9,
      color = ui_colors[["bark"]]
    ) +
    scale_x_continuous(
      breaks = month_breaks$week,
      labels = month_breaks$month,
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(labels = scales::label_comma()) +
    labs(
      title = paste0(
        "Observers are out about ",
        ratio,
        " X more in late summer than in winter"
      ),
      x = NULL,
      y = "Observer-days per week\n(all species, 2010–2026)"
    ) +
    theme_bug()
}


# TWO. raw counts vs. effort-adjusted curve
plot_raw_vs_adjusted <- function(phenology_weekly, species_name, label) {
  one <- phenology_weekly %>%
    filter(species == species_name)

  long <- bind_rows(
    one %>%
      transmute(
        week,
        value = n_records / max(n_records),
        panel = "Raw Counts = when people are looking for bugs"
      ),
    one %>%
      transmute(
        week,
        value = rate_norm,
        panel = "Adjusted for observers = when it was active"
      )
  ) %>%
    mutate(panel = fct_inorder(panel))

  raw_peak <- one$week[which.max(one$n_records)]
  adj_peak <- one$week[which.max(one$rate_smooth)]

  ggplot(long, aes(x = week, y = value)) +
    geom_area(fill = ui_colors[["forest"]], alpha = 0.25) +
    geom_line(color = ui_colors[["forest"]], linewidth = 1) +
    facet_wrap(~panel, ncol = 1) +
    scale_x_continuous(breaks = month_breaks$week, labels = month_breaks$month) +
    scale_y_continuous(breaks = c(0, 1), labels = c("none", "peak")) +
    labs(
      title = paste0(
        label,
        ": Raw counts peak in ",
        week_month_label(raw_peak),
        ", adjusted activity in ",
        week_month_label(adj_peak)
      ),
      x = NULL,
      y = NULL
    ) +
    theme_bug() +
    theme(strip.text = element_text(face = "bold", hjust = 0, size = 13))
}


# THREE. single species' graph
plot_species_curve <- function(phenology_one, label, selected_week = NULL) {
  one <- phenology_one %>%
    mutate(
      raw_scaled = n_records / max(n_records),
      tooltip = paste0(
        "Week ", week, " (", week_range_label(week), ")<br>",
        n_records, " records<br>",
        "Activity: ", round(100 * rate_norm), "% of peak",
        if_else(low_effort, "<br><i>Few observers this week</i>", "")
      )
    )

  low_weeks <- one %>% filter(low_effort)
  peak_week <- one$week[which.max(one$rate_smooth)]

  p <- ggplot(one, aes(x = week)) +
    # low-effort weeks: shaded and labeled, not shown as "no insects"
    geom_rect(
      data = low_weeks,
      aes(xmin = week - 0.5, xmax = week + 0.5, ymin = -Inf, ymax = Inf),
      fill = ui_colors[["tan"]],
      alpha = 0.6,
      inherit.aes = FALSE
    ) +
    geom_col_interactive(
      aes(y = raw_scaled, tooltip = tooltip, data_id = week),
      fill = ui_colors[["muted"]],
      alpha = 0.18,
      width = 0.9
    ) +
    geom_line(aes(y = rate_norm), color = ui_colors[["forest"]], linewidth = 1.3) +
    # points faded in low-effort weeks
    geom_point_interactive(
      aes(y = rate_norm, tooltip = tooltip, data_id = week, alpha = low_effort),
      color = ui_colors[["forest"]],
      size = 1.8
    ) +
    scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.35), guide = "none") +
    annotate(
      "text",
      x = 2.5,
      y = 1.08,
      label = "few\nobservers",
      family = app_font,
      size = 3.3,
      lineheight = 0.9,
      color = ui_colors[["muted"]]
    ) +
    scale_x_continuous(
      breaks = month_breaks$week,
      labels = month_breaks$month,
      limits = c(0.5, 52.5),
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      breaks = c(0, 0.5, 1),
      labels = c("none", "half", "peak"),
      limits = c(0, 1.15)
    ) +
    labs(
      title = paste0(label, " is most active in ", week_month_label(peak_week)),
      subtitle = "Line: activity adjusted for observers. Bars: raw record counts.",
      x = NULL,
      y = "Activity"
    ) +
    theme_bug() +
    theme(plot.subtitle = element_text(color = ui_colors[["muted"]], size = 12))

  if (!is.null(selected_week)) {
    p <- p +
      geom_vline(
        xintercept = selected_week,
        color = ui_colors[["terracotta"]],
        linewidth = 0.9,
        linetype = "dashed"
      )
  }
  p
}


# FOUR. insect clock
plot_clock <- function(metrics, view = "radial", today_week = current_week()) {
  # order rows by order group, then by peak week
  clock <- metrics %>%
    arrange(order_group, peak_week) %>%
    mutate(
      row = row_number(),
      tooltip = paste0(
        "<b>", display_name, "</b><br>",
        order_labels[as.character(order_group)], " (", order, ")<br>",
        "Active ", week_month_label(flight_start), " to ",
        week_month_label(flight_end), "<br>",
        "Peak: week ", peak_week, " (", week_month_label(peak_week), ")<br>",
        n_records, " records"
      )
    )

  p <- ggplot(clock) +
    geom_rect_interactive(
      aes(
        xmin = flight_start - 0.5,
        xmax = flight_end + 0.5,
        ymin = row - 0.42,
        ymax = row + 0.42,
        fill = order_group,
        tooltip = tooltip,
        data_id = species
      ),
      color = ui_colors[["text"]],
      linewidth = 0.05
    ) +
    geom_point_interactive(
      aes(x = peak_week, y = row, tooltip = tooltip, data_id = species),
      shape = 21,
      fill = "white",
      color = ui_colors[["text"]],
      size = 1.4,
      stroke = 0.4
    ) +
    geom_vline(
      xintercept = today_week,
      color = ui_colors[["terracotta"]],
      linewidth = 1
    ) +
    scale_fill_manual(
      values = order_colors,
      labels = order_labels,
      name = NULL,
      drop = TRUE
    ) +
    guides(fill = guide_legend(nrow = 2, override.aes = list(linewidth = 0.3))) +
    theme_bug()

  if (view == "radial") {
    p +
      scale_x_continuous(
        breaks = month_breaks$week,
        labels = month_breaks$month,
        limits = c(0.5, 52.5),
        expand = c(0, 0)
      ) +
      scale_y_continuous(limits = c(-max(clock$row) * 0.35, max(clock$row) + 1)) +
      coord_radial(expand = FALSE) +
      annotate(
        "text",
        x = today_week,
        y = -max(clock$row) * 0.35,
        label = "today",
        family = app_font,
        fontface = "bold",
        size = 4,
        color = ui_colors[["terracotta"]]
      ) +
      labs(x = NULL, y = NULL) +
      theme(
        axis.text.y = element_blank(),
        axis.text.x = element_text(size = 13, face = "bold"),
        panel.grid.major.y = element_blank()
      )
  } else {
    p +
      scale_x_continuous(
        breaks = month_breaks$week,
        labels = month_breaks$month,
        limits = c(0.5, 52.5),
        expand = c(0, 0),
        position = "top"
      ) +
      scale_y_reverse(
        breaks = clock$row,
        labels = clock$display_name,
        expand = expansion(add = 0.6)
      ) +
      annotate(
        "text",
        x = if (today_week > 5) today_week - 0.4 else today_week + 0.4,
        y = -0.2,
        label = "today",
        hjust = if (today_week > 5) 1 else 0,
        family = app_font,
        fontface = "bold",
        size = 3.6,
        color = ui_colors[["terracotta"]]
      ) +
      labs(x = NULL, y = NULL) +
      theme(
        axis.text.y = element_text(size = 11),
        panel.grid.major.y = element_blank(),
        legend.location = "plot",
        legend.justification.top = "left"
      )
  }
}


# FIVE. cleaning funnel
plot_funnel <- function(cleaning_funnel) {
  funnel <- cleaning_funnel %>%
    mutate(step = fct_rev(fct_inorder(step)))
  kept <- last(funnel$n_records) / first(funnel$n_records)

  ggplot(funnel, aes(x = n_records, y = step)) +
    geom_col(fill = ui_colors[["forest"]], width = 0.7) +
    geom_text(
      aes(label = scales::comma(n_records)),
      hjust = -0.1,
      family = app_font,
      size = 4,
      color = ui_colors[["text"]]
    ) +
    scale_x_continuous(
      labels = scales::label_comma(),
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(
      title = paste0(
        "Cleaning retained ",
        round(100 * kept),
        "% of downloaded insect records"
      ),
      x = "Records",
      y = NULL
    ) +
    theme_bug() +
    theme(panel.grid.major.y = element_blank())
}


# SIX. sparkline for species cards
sparkline_svg <- function(rate_norm, selected_week, dot_color = ui_colors[["terracotta"]], width = 160, height = 42) {
  pad <- 6
  x <- pad + (seq_along(rate_norm) - 1) / 51 * (width - 2 * pad)
  y <- height - pad - rate_norm * (height - 2 * pad)
  points <- paste(round(x, 1), round(y, 1), sep = ",", collapse = " ")
  htmltools::HTML(sprintf(
    paste0(
      '<svg width="100%%" viewBox="0 0 %s %s" aria-hidden="true" class="sparkline">',
      '<polyline points="%s" fill="none" stroke="%s" stroke-width="2"/>',
      '<circle cx="%s" cy="%s" r="4.5" fill="%s" stroke="%s" stroke-width="1"/>',
      "</svg>"
    ),
    width,
    height,
    points,
    ui_colors[["forest"]],
    round(x[selected_week], 1),
    round(y[selected_week], 1),
    dot_color,
    ui_colors[["text"]]
  ))
}
