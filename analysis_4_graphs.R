#~############################################################################~#
# Preparations ----
#~############################################################################~#

height_large_graphs <- dot_height(nrow(living_review_data))

# Comparison bar colours, by group role
comparison_fill <- c(
  most   = "#27AE60",
  top5   = "#F5B041",
  lmics  = "#D98880",
  hics   = "#B39BC8",
  least  = "#3498DB",
  botecs = "#F1948A"
)

# Helper: pull a variable for the charity matching a (fixed) name pattern
pull_charity <- function(pattern, var) {
  living_review_data %>% filter(grepl(pattern, charity, fixed = TRUE)) %>% pull({{ var }})
}

# Helper: "A (1), B (2), and C (3)" for the alt-text sentences
and_list <- function(x) {
  if (length(x) <= 1) return(paste0(x, collapse = ""))
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
}

# Combine a CpWB and a WBp1k plot into one side-by-side figure
make_double <- function(p_cpwb, p_wbp1k) {
  p_cpwb + p_wbp1k +
    plot_layout(ncol = 2)
}

#~############################################################################~#
# WBp1k graph ----
#~############################################################################~#

p_WBp1k <- dot_plot(
  living_review_data, "WBp1k", sign = 1, label = fmt_wbp1k,
  x_title = "WELLBYs created per $1,000 donated",
  x_max = current_settings$max_x_WBp1k, x_step = current_settings$breaks_x_WBp1k,
  # The lowest-ranked charities, at the bottom, have the shortest bars
  corner = "bottom right"
)

# Alt-text for the plot
guide_dogs_wbp1k <- pull_charity("Guide Dogs", WBp1k)

# The leading charities are read off the data rather than named by hand, so the
# alt-text keeps up when the ranking changes.
top_charities_wbp1k <- living_review_data_in_sample %>%
  arrange(desc(WBp1k)) %>% slice_head(n = 4)

title_WBp1k <- paste0(
  "Dot plot of ", nrow(living_review_data), " interventions ranked by WELLBYs created per $1,000 donated. ",
  "LMIC interventions dominate the top, led by ",
  and_list(paste0(top_charities_wbp1k$charity, " (", fmt_wbp1k(top_charities_wbp1k$WBp1k), ")")), ". ",
  "HIC interventions cluster near zero, and the least cost-effective charity in the sample, ",
  least_cost_effective_charity, ", produces just ",
  fmt_wbp1k(least_cost_effective_row$WBp1k), " WELLBYs per $1,000 donated",
  if (length(guide_dogs_wbp1k) > 0)
    paste0(" and Guide Dogs UK produces just ", fmt_wbp1k(guide_dogs_wbp1k), " WELLBYs per $1,000")
  else "",
  "."
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "WBp1k"),
  plot = p_WBp1k,
  width = 3000,
  height = height_large_graphs,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = title_WBp1k
)

#~=======================================================~=
## WBp1k, long form ----
#~=======================================================~=

# Portrait, for the roll-up banner, whose white card is about 71 x 104 cm. Every
# version gets the same row height, so only_add_typical_acts fills the card.
height_long <- 0.8 + 0.39 * nrow(living_review_data)

# How many rows the legend box sits above the bottom one, turned into a fraction of the
# plot's height
legend_lift_rows <- 3

p_WBp1k_long <- dot_plot(
  living_review_data, "WBp1k", sign = 1, label = fmt_wbp1k,
  x_title = "WELLBYs created per $1,000 donated",
  x_max = current_settings$max_x_WBp1k, x_step = current_settings$breaks_x_WBp1k,
  corner = "bottom right", y_label = "charity_label_living", line_width = 0.8,
  width = 8, height = height_long
) +
  theme(
    legend.position.inside = c(1 - legend_inset, (0.82 + 0.39 * legend_lift_rows) / height_long),
    axis.text.y = ggtext::element_markdown(size = axis_text_size, lineheight = 1.1)
  )

# 525 dpi: about 150 dpi when printed at the card's 71 cm
hli_double_save(
  filename_no_end = file.path(graph_dir, "WBp1k_long"),
  plot = p_WBp1k_long,
  width = 8,
  height = height_long,
  units = "in",
  dpi = 525,
  set_svg_same_ratio = TRUE,
  svg_title = title_WBp1k
)

#~############################################################################~#
# CpWB graph ----
#~############################################################################~#

p_CpWB <- dot_plot(
  living_review_data, "CpWB", sign = -1, label = scales::dollar_format(),
  x_title = "Cost per WELLBY ($)", x_labels = scales::dollar,
  x_max = current_settings$max_x_CpWB, x_step = current_settings$breaks_x_CpWB,
  # The cheapest charities, at the top, have the shortest bars
  corner = "top right"
)

# Alt-text for the plot
fmt_cpwb        <- function(x) scales::dollar(round(x, 0))
guide_dogs_cpwb <- pull_charity("Guide Dogs", CpWB)

top_charities_cpwb <- living_review_data_in_sample %>%
  arrange(CpWB) %>% slice_head(n = 4)

title_CpWB <- paste0(
  "Dot plot of ", nrow(living_review_data), " interventions ranked by cost per WELLBY. ",
  "LMIC interventions dominate the cheapest end, led by ",
  and_list(paste0(top_charities_cpwb$charity, " (", fmt_cpwb(top_charities_cpwb$CpWB), ")")), ". ",
  "HIC interventions cluster at the expensive end, and the least cost-effective charity in the sample, ",
  least_cost_effective_charity, ", costs ",
  fmt_cpwb(least_cost_effective_row$CpWB), " per WELLBY",
  if (length(guide_dogs_cpwb) > 0)
    paste0(" and Guide Dogs UK costs ", fmt_cpwb(guide_dogs_cpwb))
  else "",
  "."
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "CpWB"),
  plot = p_CpWB,
  width = 3000,
  height = height_large_graphs,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = title_CpWB
)

#~============================================================================~=
## Combined dot plot (CpWB + WBp1k) ----
#~============================================================================~=

p_double <- make_double(p_CpWB, p_WBp1k)

hli_double_save(
  filename_no_end = file.path(graph_dir, "double"),
  plot = p_double,
  width = 6000,
  height = height_large_graphs,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste(title_CpWB, title_WBp1k)
)

#~############################################################################~#
# CpWB graph - HIC charities only ----
#~############################################################################~#

hic_data <- living_review_data %>% filter(country_income_simple == "HICs")

p_CpWB_HIC <- dot_plot(
  hic_data, "CpWB", sign = -1, label = scales::dollar_format(),
  x_title = "Cost per WELLBY ($) - High-Income Countries", x_labels = scales::dollar,
  x_max = current_settings$max_x_CpWB, x_step = current_settings$breaks_x_CpWB,
  corner = "top right", note = FALSE
) +
  # Centred, the long title runs past the image's right edge
  theme(axis.title.x = element_text(hjust = 1))

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "CpWB_HIC"),
  plot = p_CpWB_HIC,
  width = 3000,
  height = dot_height(nrow(hic_data)),
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting
)

#~############################################################################~#
# Evaluator comparison ----
#~############################################################################~#

#~=======================================================~=
## Preparation ----
#~=======================================================~=

living_review_data_evaluators <- living_review_data %>% group_by(evaluator) %>%
  summarise(
    n_charities = n(),
    mean_CpWB = geom_mean(CpWB, na.rm = T),
    min_CpWB = min(CpWB, na.rm = T),
    max_CpWB = max(CpWB, na.rm = T),
    ratio_CpWB = max_CpWB/min_CpWB,
    mean_WBp1k = geom_mean(WBp1k, na.rm = T),
    min_WBp1k = min(WBp1k, na.rm = T),
    max_WBp1k = max(WBp1k, na.rm = T),
    ratio_WBp1k = max_WBp1k/min_WBp1k
  ) %>%
  arrange(desc(mean_WBp1k))

# Order the evaluators from most to least cost-effective (top to bottom of the y
# axis).
evaluator_order <- living_review_data_evaluators %>%
  arrange(mean_WBp1k) %>% pull(evaluator)

living_review_data_evaluators <- living_review_data_evaluators %>%
  mutate(evaluator = factor(evaluator, levels = evaluator_order))
living_review_data_by_evaluator <- living_review_data %>%
  mutate(evaluator = factor(evaluator, levels = evaluator_order))

text_size_evaluators <- ratio_size

# 225 px a row
evaluators_height <- 225 * max(nrow(living_review_data_evaluators), 4)

#~=======================================================~=
## CpWB ----
#~=======================================================~=

p_evaluators_CpWB <- living_review_data_by_evaluator %>%
  ggplot(aes(y = evaluator, x = CpWB,
             color = evaluator)) +
  geom_point(shape = 16, alpha = 0.7) +
  geom_segment(
    data = living_review_data_evaluators,
    aes(y = evaluator, yend = evaluator, x = min_CpWB, xend = max_CpWB, color = evaluator),
    linewidth = 1, alpha = 0.5
  ) +
  geom_point(
    data = living_review_data_evaluators,
    aes(y = evaluator, x = mean_CpWB),
    shape = 13, size = 5, alpha = 1
  ) +
  geom_text(
    data = living_review_data_evaluators,
    aes(y = evaluator, x = mean_CpWB, label = scales::dollar_format()(mean_CpWB)),
    hjust = -0.1, color = "black", size = text_size_evaluators, alpha = 1,
    vjust = -1.5
  ) +
  geom_text(
    data = living_review_data_evaluators,
    aes(y = evaluator, x = mean_CpWB, label = paste0("×", round(ratio_CpWB, 0))),
    hjust = -0.1, color = "black", size = text_size_evaluators, alpha = 1,
    vjust = 2,
  ) +
  scale_x_continuous(
    labels = scales::dollar,
    breaks = seq(0, current_settings$max_x_evaluators_CpWB, current_settings$breaks_x_evaluators_CpWB),
    expand = dot_expand
  ) +
  evaluator_color_scale +
  theme_charts() +
  ylab("") +
  xlab("Average cost per WELLBY ($)") +
  theme(legend.position = "none")

# Alt-text for the plot
fmt_cpwb_eval <- function(ev) {
  scales::dollar(round(
    living_review_data_evaluators %>% filter(evaluator == ev) %>% pull(mean_CpWB), 0
  ))
}

eval_by_cpwb <- living_review_data_evaluators %>% arrange(mean_CpWB)
title_evaluators_CpWB <- paste0(
  "Chart comparing average cost per WELLBY by evaluator: ",
  and_list(paste0(eval_by_cpwb$evaluator, " (", sapply(as.character(eval_by_cpwb$evaluator), fmt_cpwb_eval), ")")),
  "."
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "evaluators_CpWB"),
  plot = p_evaluators_CpWB,
  width = 8*300,
  height = evaluators_height,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = title_evaluators_CpWB
)

#~=======================================================~=
## WBp1k ----
#~=======================================================~=

p_evaluators_WBp1k <- living_review_data_by_evaluator %>%
  ggplot(aes(y = evaluator, x = WBp1k,
             color = evaluator)) +
  geom_point(shape = 16, alpha = 0.7) +
  geom_segment(
    data = living_review_data_evaluators,
    aes(y = evaluator, yend = evaluator, x = min_WBp1k, xend = max_WBp1k, color = evaluator),
    linewidth = 1, alpha = 0.5
  ) +
  geom_point(
    data = living_review_data_evaluators,
    aes(y = evaluator, x = mean_WBp1k),
    shape = 13, size = 5, alpha = 1
  ) +
  geom_text(
    data = living_review_data_evaluators,
    aes(y = evaluator, x = mean_WBp1k, label = round_c(mean_WBp1k)),
    hjust = -0.1, color = "black", size = text_size_evaluators, alpha = 1,
    vjust = -1.5
  ) +
  geom_text(
    data = living_review_data_evaluators,
    aes(y = evaluator, x = mean_WBp1k, label = paste0("×", round(ratio_WBp1k, 0))),
    hjust = -0.1, color = "black", size = text_size_evaluators, alpha = 1,
    vjust = 2,
  ) +
  scale_x_continuous(
    breaks = seq(0, current_settings$max_x_evaluators_WBp1k, current_settings$breaks_x_evaluators_WBp1k),
    expand = dot_expand
  ) +
  evaluator_color_scale +
  theme_charts() +
  ylab("") +
  xlab("Average WELLBY created per $1,000 donated") +
  theme(legend.position = "none")

# Alt-text for the plot
fmt_WBp1k_eval <- function(ev) {
  round_c(living_review_data_evaluators %>% filter(evaluator == ev) %>% pull(mean_WBp1k))
}

eval_by_wbp1k <- living_review_data_evaluators %>% arrange(desc(mean_WBp1k))
title_evaluators_WBp1k <- paste0(
  "Chart comparing average WELLBYs created per $1,000 donated by evaluator: ",
  and_list(paste0(eval_by_wbp1k$evaluator, " (", sapply(as.character(eval_by_wbp1k$evaluator), fmt_WBp1k_eval), ")")),
  "."
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "evaluators_WBp1k"),
  plot = p_evaluators_WBp1k,
  width = 8*300,
  height = evaluators_height,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = title_evaluators_WBp1k
)

#~=======================================================~=
## Combined evaluators (CpWB + WBp1k) ----
#~=======================================================~=

p_evaluators_double <- make_double(p_evaluators_CpWB, p_evaluators_WBp1k)

hli_double_save(
  filename_no_end = file.path(graph_dir, "evaluators_double"),
  plot = p_evaluators_double,
  width = 16*300,
  height = evaluators_height,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste(title_evaluators_CpWB, title_evaluators_WBp1k)
)

#~############################################################################~#
# Comparison ----
#~############################################################################~#

#~=======================================================~=
## Preparation ----
#~=======================================================~=

# The arrows between groups are laid out from the data, in inches on the saved chart,
# so they leave room around the numbers whatever the values: each starts and ends just
# right of a value label, leaves level with its source, runs out to the right of every
# label in the rows it passes and comes back level with its target. Longer comparisons
# arch outside shorter ones, and each "×" label sits on its arc on a white patch.

arrow_gap <- 0.08  # inches between a value label and an arrow end

# The groups each chart compares, from and to
comparison_pairs <- function(data) {
  pairs <- list(c("most", "least"), c("most", "hics"), c("top5", "hics"), c("lmics", "hics"))
  if ("botecs" %in% data$group) pairs <- c(pairs, list(c("most", "botecs")))
  pairs
}

# Point t along a cubic Bézier curve
bezier <- function(t, p0, p1, p2, p3) {
  (1 - t)^3 * p0 + 3 * (1 - t)^2 * t * p1 + 3 * (1 - t) * t^2 * p2 + t^3 * p3
}

comparison_chart <- function(data, value, sign, label_fmt, x_labels, x_title,
                             width = 8, height = current_settings$comparison_height / 300) {

  data$label <- label_fmt(data[[value]])
  data$row   <- match(data$charity, levels(reorder(data$charity, sign * data[[value]])))
  n          <- nrow(data)
  fill       <- setNames(comparison_fill[data$group], data$charity)

  base <- function(x_max) {
    # The last tick's label is centred on the panel's end, so the plot keeps half its width
    # as a right margin
    ticks     <- pretty(c(0, x_max))
    last_tick <- max(ticks[ticks <= x_max])
    tick_text <- if (is.function(x_labels)) x_labels(last_tick) else format(last_tick)
    tick_size <- axis_text_size / .pt
    right_pt  <- text_inches(tick_text, tick_size) * 72 / 2 + 4

    ggplot(data, aes(x = .data[[value]], y = reorder(charity, sign * .data[[value]]), fill = charity)) +
      geom_col(width = 0.4) +
      geom_text(aes(label = label), hjust = -0.1, color = "black", size = value_size) +
      scale_x_continuous(
        breaks = pretty(c(0, x_max)),
        labels = x_labels,
        limits = c(0, x_max),
        # Keep the arcs' points past the limit, in the padding, instead of dropping them
        oob = scales::oob_keep,
        expand = bar_expand
      ) +
      scale_fill_manual(values = fill) +
      theme_charts() +
      ylab("") +
      xlab(x_title) +
      theme(
        legend.position = "none",
        plot.margin = margin(5.5, max(5.5, right_pt), 5.5, 5.5)
      )
  }

  pairs  <- comparison_pairs(data)
  from   <- sapply(pairs, function(p) which(data$group == p[1]))
  to     <- sapply(pairs, function(p) which(data$group == p[2]))
  ratios <- paste0("×", round(pmax(data[[value]][from], data[[value]][to]) /
                              pmin(data[[value]][from], data[[value]][to]), 0))
  ratio_w <- text_inches(ratios, ratio_size, bold = TRUE) + 0.06
  ratio_h <- ratio_size * .pt / 72 * 1.35

  # Everything for one axis end, in inches, then back in data units
  layout <- function(x_max) {
    pin   <- panel_inches(base(x_max), width, height)
    x_rng <- x_max * 1.05
    in_x  <- function(x) x / x_rng * pin[["w"]]
    in_y  <- function(y) (y - 0.4) / (n + 0.2) * pin[["h"]]
    dx    <- function(i) i / pin[["w"]] * x_rng
    dy    <- function(i) i / pin[["h"]] * (n + 0.2) + 0.4
    row_h <- pin[["h"]] / (n + 0.2)

    # hjust = -0.1 starts a label a tenth of its width past its bar
    label_end <- in_x(data[[value]]) + 1.1 * text_inches(data$label, value_size)
    anchor    <- label_end + arrow_gap
    row_y     <- in_y(data$row)
    t         <- seq(0, 1, length.out = 80)

    curve_at <- function(k, xr) {
      list(x = bezier(t, anchor[from[k]], xr, xr, anchor[to[k]]),
           y = bezier(t, row_y[from[k]], row_y[from[k]], row_y[to[k]], row_y[to[k]]))
    }

    peaks <- rep(NA_real_, length(pairs))
    paths <- list()
    for (k in order(abs(data$row[from] - data$row[to]))) {
      r       <- range(data$row[c(from[k], to[k])])
      between <- which(data$row > r[1] & data$row < r[2])
      # Outside every shorter arc it shares rows with, far enough for that arc's label
      inside  <- which(!is.na(peaks) & sapply(seq_along(pairs), function(j) {
        rj <- range(data$row[c(from[j], to[j])]); rj[1] < r[2] && rj[2] > r[1]
      }))
      peak <- max(c(anchor[c(from[k], to[k])] + 0.15,
                    label_end[between] + arrow_gap + max(ratio_w) / 2,
                    peaks[inside] + max(ratio_w) / 2 + arrow_gap))
      # The peak is at t = 0.5: x = 0.75 xr + 0.125 (start + end)
      xr <- (peak - 0.125 * (anchor[from[k]] + anchor[to[k]])) / 0.75
      # Push further out until it clears every label in the rows it passes
      for (i in 1:30) {
        cv    <- curve_at(k, xr)
        short <- sapply(between, function(b) {
          near <- abs(cv$y - row_y[b]) < row_h / 2
          if (!any(near)) 0 else max(0, label_end[b] + arrow_gap - min(cv$x[near]))
        })
        if (!length(short) || max(short) == 0) break
        xr <- xr + max(short) / 0.75
      }
      peaks[k]   <- 0.75 * xr + 0.125 * (anchor[from[k]] + anchor[to[k]])
      paths[[k]] <- data.frame(id = k, x = dx(cv$x), y = dy(cv$y), tx = cv$x, ty = cv$y)
    }

    # Labels at the peak; one that would overlap a placed one slides along its arc
    boxes <- data.frame()
    for (k in order(peaks)) {
      p   <- paths[[k]]
      try <- c(0.5, 0.45, 0.55, 0.4, 0.6, 0.35, 0.65, 0.3, 0.7)
      for (tt in try) {
        i  <- which.min(abs(t - tt))
        bx <- c(p$tx[i] - ratio_w[k] / 2, p$tx[i] + ratio_w[k] / 2)
        by <- c(p$ty[i] - ratio_h / 2, p$ty[i] + ratio_h / 2)
        clash <- nrow(boxes) > 0 && any(boxes$x0 < bx[2] & boxes$x1 > bx[1] & boxes$y0 < by[2] & boxes$y1 > by[1])
        if (!clash) break
      }
      boxes <- rbind(boxes, data.frame(k = k, x0 = bx[1], x1 = bx[2], y0 = by[1], y1 = by[2]))
    }

    list(
      paths  = do.call(rbind, paths),
      boxes  = transform(boxes, x0 = dx(x0), x1 = dx(x1), y0 = dy(y0), y1 = dy(y1),
                         label = ratios[k]),
      x_need = dx(max(c(sapply(paths, function(p) max(p$tx)), boxes$x1, label_end))) / 1.05
    )
  }

  # Widen the axis until everything fits, then round its end up to a tick
  x_max <- max(data[[value]]) * 1.3
  for (i in 1:6) {
    lay   <- layout(x_max)
    if (lay$x_need <= x_max) break
    step  <- diff(pretty(c(0, lay$x_need)))[1]
    x_max <- ceiling(lay$x_need / step) * step
  }

  base(x_max) +
    geom_path(
      data = lay$paths, aes(x = x, y = y, group = id), inherit.aes = FALSE,
      colour = "black", linewidth = 0.5,
      arrow = arrow(length = unit(0.07, "in"), type = "closed")
    ) +
    geom_rect(
      data = lay$boxes, aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), inherit.aes = FALSE,
      fill = "white", colour = NA
    ) +
    geom_text(
      data = lay$boxes, aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = label), inherit.aes = FALSE,
      size = ratio_size, fontface = "bold", family = "Montserrat HLI"
    )
}

#~=======================================================~=
## CpWB ----
#~=======================================================~=

p_comparison_CpWB <- comparison_chart(
  data_comparison, "CpWB", sign = -1,
  label_fmt = function(x) scales::dollar(round(x, 0)),
  x_labels = scales::dollar,
  x_title = "Average cost per WELLBY ($)"
)

# Alt-text for the plot
dc_top5  <- cmp("top5", CpWB)
dc_hics  <- cmp("hics", CpWB)
dc_most  <- cmp("most", CpWB)
dc_least <- cmp("least", CpWB)
dc_botec <- cmp("botecs", CpWB)
fmt_dc   <- function(x) scales::dollar(round(x, 0))

title_comparison_CpWB <- paste0(
  "Bar chart showing cost per WELLBY across charity groups. ",
  "Top 5 LMIC charities (", fmt_dc(dc_top5), ") are ",
  round(dc_hics / dc_top5, 0), " times cheaper than UK charities (", fmt_dc(dc_hics), "). ",
  most_cost_effective_charity, " (", fmt_dc(dc_most), ") is ",
  round(dc_least / dc_most, 0), " times more cost-effective than the least cost-effective ",
  "evaluated charity, ", least_cost_effective_charity, " (", fmt_dc(dc_least), ")",
  if (current_settings$version %in% c("all", "only_add_typical_acts") && length(dc_botec) > 0)
    paste0(" and ", round(dc_botec / dc_most, 0), " times more cost-effective than an average of ",
           "Guide Dogs and helping with homelessness (", fmt_dc(dc_botec), ")")
  else "",
  "."
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "comparison_CpWB"),
  plot = p_comparison_CpWB,
  width = 8*300,
  height = current_settings$comparison_height,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = title_comparison_CpWB
)

#~=======================================================~=
## WBp1k ----
#~=======================================================~=

p_comparison_WBp1k <- comparison_chart(
  data_comparison, "WBp1k", sign = 1,
  label_fmt = function(x) round_c(x, 2),
  x_labels = waiver(),
  x_title = "Average WELLBYs created per $1,000 donated"
)

# Alt-text for the plot
dc_top5  <- cmp("top5", WBp1k)
dc_hics  <- cmp("hics", WBp1k)
dc_most  <- cmp("most", WBp1k)
dc_least <- cmp("least", WBp1k)
dc_botec <- cmp("botecs", WBp1k)
fmt_dc   <- function(x) round_c(x, 2)

title_comparison_WBp1k <- paste0(
  "Bar chart showing WELLBYs created per $1,000 donated across charity groups. ",
  "Top 5 LMIC charities (", fmt_dc(dc_top5), ") are ",
  round(dc_top5 / dc_hics, 0), " times more cost-effective than UK charities (", fmt_dc(dc_hics), "). ",
  most_cost_effective_charity, " (", fmt_dc(dc_most), ") is ",
  round(dc_most / dc_least, 0), " times more cost-effective than the least cost-effective ",
  "evaluated charity, ", least_cost_effective_charity, " (", fmt_dc(dc_least), ")",
  if (current_settings$version %in% c("all", "only_add_typical_acts") && length(dc_botec) > 0)
    paste0(" and ", round(dc_most / dc_botec, 0), " times more cost-effective than an average of ",
           "Guide Dogs and helping with homelessness (", fmt_dc(dc_botec), ")")
  else "",
  "."
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "comparison_WBp1k"),
  plot = p_comparison_WBp1k,
  width = 8*300,
  height = current_settings$comparison_height,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = title_comparison_WBp1k
)

#~=======================================================~=
## Combined comparison (CpWB + WBp1k) ----
#~=======================================================~=

p_comparison_double <- make_double(p_comparison_CpWB, p_comparison_WBp1k)

hli_double_save(
  filename_no_end = file.path(graph_dir, "comparison_double"),
  plot = p_comparison_double,
  width = 16*300,
  height = current_settings$comparison_height,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste(title_comparison_CpWB, title_comparison_WBp1k)
)
