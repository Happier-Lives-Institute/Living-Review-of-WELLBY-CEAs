#~############################################################################~#
# Charity comparisons ----
#~############################################################################~#

# Alt-text: "A (1), B (2), C (3), and D (4)", the leaders read off the data so
# the sentence keeps up when the ranking changes
leaders_text <- function(dat, n = 4) {
  top <- dat %>% arrange(desc(WBp1k)) %>% slice_head(n = n)
  x <- paste0(top$charity, " (", fmt_wbp1k(top$WBp1k), ")")
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
}

#~=======================================================~=
## Evaluated charities ----
#~=======================================================~=

axis_cc <- wbp1k_axis(charity_comparison_data$WBp1k)

p_charity_comparisons <- dot_plot(
  charity_comparison_data, "WBp1k", sign = 1, label = fmt_wbp1k,
  x_title = "WELLBYs created per $1,000 donated",
  x_max = axis_cc$max, x_step = axis_cc$step,
  # Ten rows leave no corner big enough for the legend
  corner = "outside right", note = FALSE,
  colour = "recommendation", colour_scale = recommendation_color_scale
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "charity_comparisons"),
  plot = p_charity_comparisons,
  width = 3000,
  height = dot_height(nrow(charity_comparison_data)),
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste0(
    "Dot plot of ", nrow(charity_comparison_data), " charities evaluated by HLI, ranked by WELLBYs created per $1,000 donated, ",
    "led by ", leaders_text(charity_comparison_data), ". ",
    "GiveDirectly, the cash transfer benchmark, scores ", round_c(charity_comparison_data %>% filter(charity == "GiveDirectly") %>% pull(WBp1k), 1), "."
  )
)

#~=======================================================~=
## Clickable charity links ----
#~=======================================================~=

svg_link_bold_labels(
  svg_path = file.path(graph_dir, "charity_comparisons.svg"),
  charity  = charity_comparison_data$charity,
  url      = charity_comparison_data$url
)

#~=======================================================~=
## Wider figure ----
#~=======================================================~=

charity_comparisons_wide <- living_review_data

p_WBp1k_wide <- dot_plot(
  charity_comparisons_wide, "WBp1k", sign = 1, label = fmt_wbp1k,
  x_title = "WELLBYs created per $1,000 donated",
  x_max = current_settings$max_x_WBp1k, x_step = current_settings$breaks_x_WBp1k,
  corner = "bottom right",
  colour = "recommendation", colour_scale = recommendation_color_scale
)

# Save the plot
hli_double_save(
  filename_no_end = file.path(graph_dir, "charity_comparisons_full_WBp1k"),
  plot = p_WBp1k_wide,
  width = 3000,
  height = dot_height(nrow(charity_comparisons_wide)),
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste0(
    "Dot plot of ", nrow(charity_comparisons_wide), " charities ranked by WELLBYs created per $1,000 donated, ",
    "led by ", leaders_text(charity_comparisons_wide), ". ",
    "The least cost-effective, ", least_cost_effective_charity, ", produces just ",
    fmt_wbp1k(least_cost_effective_row$WBp1k), " WELLBYs per $1,000 donated",
    if (length(guide_dogs <- charity_comparisons_wide %>% filter(charity == "Guide Dogs UK") %>% pull(WBp1k)) > 0)
      paste0(", and Guide Dogs UK just ", fmt_wbp1k(guide_dogs))
    else "",
    "."
  )
)

#~=======================================================~=
## Clickable charity links (wider figure) ----
#~=======================================================~=
# Only the charities HLI evaluated are linked.

svg_link_bold_labels(
  svg_path = file.path(graph_dir, "charity_comparisons_full_WBp1k.svg"),
  charity  = charity_comparisons_wide$charity,
  url      = ifelse(
    charity_comparisons_wide$evaluator == "Happier Lives Institute",
    charity_comparisons_wide$report_url,
    NA_character_
  )
)

#~############################################################################~#
# x1000 times ----
#~############################################################################~#

#~=======================================================~=
## Ratios ----
#~=======================================================~=
# cmp() (dependencies.R) reads data_comparison, which analysis_3_graph_data.R builds per version.
# A category a version does not contain gives no ratio.

ratio_or_na <- function(x, y) {
  if(length(x) == 0 || length(y) == 0) NA_real_ else round(x / y, 0)
}

#~=======================================================~=
## Bar graph ----
#~=======================================================~=

bar_graph_order <- c(1:7, 9, 8)

# "Pure Earth (Ghana)" -> "Pure Earth", so the label has one pair of brackets
short_name <- function(x) sub(" \\(.*\\)$", "", x)

bar_graph_label <- c(
  "Average charity",
  "General public guess (Graham et al.)",
  "General public guess (Caviola et al.)",
  "General public guess (HLI/Prolific)",
  "Expert guess (Caviola et al.)",
  "HLI data (Top 5 vs UK charities)",
  paste0("HLI data (", short_name(most_cost_effective_charity), " vs ", short_name(least_cost_effective_charity), ")"),
  "HLI data-informed guess",
  paste0("HLI data (", short_name(most_cost_effective_charity), " vs\nextending beyond sample)")
)

bar_graph_simple_label <- c(
  "Average charity",
  "Public guess of best charity",
  "Public guess of best charity",
  "Public guess of best charity",
  "Expert guess of best charity",
  "Top 5 vs UK average in data",
  "Top 1 vs least cost-effective in data",
  "Informed estimate",
  "Top 1 vs everyday charitable donations"
)

bar_graph_color <- c(
  "#A6CEE3",
  "#B2DF8A",
  "#FDBF6F",
  "#CAB2D6",
  "#00ACC1",
  "#FFA726",
  "#29B6F6",
  "#66BB6A",
  "#AB47BC"
)

# "×1,000", as on the comparison charts
times_label <- function(x) paste0("×", format(x, big.mark = ",", trim = TRUE))

plot_ratio_bar <- function(
    data,
    x_label = "Cost-effectiveness ratio",
    order_col = "ratio",
    y_col = "label"
) {
  # The axis runs 15% past the largest ratio, for its label, so no bar is ever dropped
  ticks <- pretty(c(0, 1.15 * max(data$ratio, na.rm = TRUE)))
  ggplot(data, aes(y = reorder(.data[[y_col]], -.data[[order_col]]), x = ratio, fill = color)) +
    geom_bar(stat = "identity", width = 0.33) +
    geom_text(aes(label = times_label(ratio)), hjust = -0.2, size = value_size) +
    scale_fill_identity() +
    labs(y = "", x = x_label) +
    scale_x_continuous(
      expand = bar_expand,
      limits = c(0, max(ticks)),
      breaks = ticks
    ) +
    theme_charts() +
    theme(legend.position = "none")
}

#~=======================================================~=
## Ratio bars ----
#~=======================================================~=

ratio_bar_data <- data.frame(
  order        = bar_graph_order,
  ratio        = c(1, 1.4, 1.5, 3, 100,
                   ratio_or_na(cmp("hics", CpWB), cmp("top5", CpWB)),
                   ratio_or_na(cmp("least", CpWB), cmp("most", CpWB)),
                   1000,
                   ratio_or_na(cmp("botecs", CpWB), cmp("most", CpWB))
  ),
  label        = bar_graph_label,
  simple_label = bar_graph_simple_label,
  color        = bar_graph_color
)

#~=======================================================~=
## Figures for the website ----
#~=======================================================~=
# Read by the website's "1,000 times" page through the HLI Dynamic Data store,
# as living_review.* keys (website/plugins/dynamic-data/living_review.py)

cpwb_of <- function(name) {
  scales::dollar(living_review_data %>% filter(charity == name) %>% pull(CpWB), accuracy = 1)
}
times <- function(x) format(x, big.mark = ",")

# A ratio a version cannot compute is left out rather than written as "NA"
jsonlite::write_json(Filter(function(v) length(v) > 0 && !identical(v, "NA"), list(
  n_charities             = nrow(living_review_data),
  most_charity            = most_cost_effective_charity,
  least_charity           = least_cost_effective_charity,
  ratio_top5_vs_uk        = times(ratio_or_na(cmp("hics", CpWB), cmp("top5", CpWB))),
  ratio_most_vs_least     = times(ratio_or_na(cmp("least", CpWB), cmp("most", CpWB))),
  ratio_most_vs_botecs    = times(ratio_or_na(cmp("botecs", CpWB), cmp("most", CpWB))),
  ratio_most_vs_guide_dogs = times(ratio_or_na(
    living_review_data %>% filter(charity == "Guide Dogs UK") %>% pull(CpWB), cmp("most", CpWB))),
  botecs_cpwb             = scales::dollar(cmp("botecs", CpWB), accuracy = 1),
  guide_dogs_cpwb         = cpwb_of("Guide Dogs UK"),
  homeless_housing_cpwb   = cpwb_of("Hypothetical homeless charity (2)"),
  homeless_cash_cpwb      = cpwb_of("Hypothetical homeless charity (1)")
)), file.path(graph_dir, "website_values.json"), auto_unbox = TRUE, pretty = TRUE)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
### Graph (select information and order) ----
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

bar_graph_hli_guess <- ratio_bar_data %>%
  filter(label %ni% c(
    "General public guess (Graham et al.)",
    "General public guess (Caviola et al.)"
  )) %>%
  mutate(label = str_wrap(label, width = 30)) %>%
  plot_ratio_bar(order_col = "order")

hli_double_save(
  filename_no_end = file.path(graph_dir, "ratio_bar"),
  plot = bar_graph_hli_guess,
  width = 8,
  height = 4,
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste0(
    "Bar chart comparing estimates of how much better the best charity is than ",
    "the average. The general public guesses ", ratio_bar_data$ratio[ratio_bar_data$label == "General public guess (HLI/Prolific)"],
    " times; experts guess ", ratio_bar_data$ratio[ratio_bar_data$label == "Expert guess (Caviola et al.)"], " times. ",
    "HLI data shows ",
    ratio_or_na(cmp("hics", CpWB), cmp("top5", CpWB)),
    " times (top 5 vs UK charities), ",
    ratio_or_na(cmp("least", CpWB), cmp("most", CpWB)),
    " times (", most_cost_effective_charity, " vs ", least_cost_effective_charity, "), and up to ",
    ratio_or_na(cmp("botecs", CpWB), cmp("most", CpWB)),
    " times when extending beyond the sample. HLI's overall informed estimate is 1,000 times."
  )
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
### Graph (average charity and public guess) ----
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

bar_graph_public_guess <- ratio_bar_data %>%
  mutate(
    label = recode(
      label,
      "Average charity" = "Average charity",
      "General public guess (HLI/Prolific)" = "General public guess"
    )
  ) %>% filter(label %in% c("Average charity", "General public guess")) %>%
  ggplot(aes(x = label, y = ratio, fill = color)) +
  geom_bar(stat = "identity", width = 0.33) +
  geom_text(aes(label = times_label(ratio)), vjust = -1, size = value_size) +
  scale_fill_identity() +
  labs(
    x = "",
    y = "Cost-effectiveness ratio"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  theme_charts() +
  theme(legend.position = "none")

hli_double_save(
  filename_no_end = file.path(graph_dir, "ratio_bar_public_guess"),
  plot = bar_graph_public_guess,
  width = 6,
  height = 3.5,
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste0(
    "Bar chart of what the general public thinks. Asked how much more ",
    "cost-effective the best charity is than an average one, people guess ",
    ratio_bar_data$ratio[ratio_bar_data$label == "General public guess (HLI/Prolific)"], " times."
  )
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
### Charity line ----
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
dat_charity_line <- living_review_data_in_sample %>%
  mutate(inv_rank = rank(WBp1k, ties.method = "first"))

# The slide's example charities: the least and most cost-effective from the data, and
# StrongMinds as the psychotherapy example (an editorial choice, with its own wording)
example_charity <- "StrongMinds"

point_of <- function(name) dat_charity_line %>% filter(charity == name)
least_pt <- point_of(least_cost_effective_charity)
most_pt  <- point_of(most_cost_effective_charity)
ex_pt    <- point_of(example_charity)

lowest_WBp1k <- least_pt$WBp1k
lay_impact    <- lowest_WBp1k*3
expert_impact <- lowest_WBp1k*100

# "~x900": the ratio to the least cost-effective, to one significant figure
impact_x <- function(x) paste0("~x", format(signif(x / lowest_WBp1k, 1), big.mark = ","))

# Slide text wraps at about 24 characters
wrap_br <- function(x) gsub("\n", "<br>", str_wrap(x, 24))

# Positions follow the data: heights as a share of the axis, offsets as a share of the
# number of charities
y_ticks  <- pretty(c(0, max(dat_charity_line$WBp1k)))
y_top    <- max(y_ticks)
lift     <- 0.05 * y_top
n_ranks  <- nrow(dat_charity_line)
step_in  <- 0.12 * n_ranks

hli_blue <- "#1c5fb8"

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
### Charity line (dark version - simple) ----
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

p_charity_line_dark_simple <- dat_charity_line %>%
  ggplot(aes(
    y = WBp1k,
    x = inv_rank
  )) +
  geom_smooth(
    aes(group = 1),
    method = "loess",
    formula = y ~ x,
    span = 0.2,
    se = F,
    colour = "white",
    linewidth = 1.5
  ) +
  scale_shape_manual(
    name = "Country charity operates in",
    values = c("HICs" = 18, "LMICs" = 16)
  ) +
  scale_color_manual(
    name = "Recommendation level",
    values = c(
      "Top Charity"               = "#82b8ff",
      "Promising Charity"         = "#fc9736",
      "Honourable Mention"        = "#ffe655",
      "Not Currently Recommended" = "#c0c0c0"
    ),
    limits = c("Top Charity", "Promising Charity", "Honourable Mention", "Not Currently Recommended")
  ) +
  scale_y_continuous(
    breaks = y_ticks,
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0.2, 0.35))
  ) +
  annotate("text", x = Inf, y = -Inf, label = paste0("Data: HLI (", format(Sys.Date(), "%Y"), ")"),
           hjust = 1.1, vjust = -0.5, size = 4, colour = "white") +
  # Annotation: the least cost-effective charity
  annotate("segment", x = least_pt$inv_rank, xend = least_pt$inv_rank, y = 1.2 * lift, yend = lowest_WBp1k + 0.05 * lift,
           colour = "white") +
  annotate(
    "richtext", x = least_pt$inv_rank - 0.5, y = 1.5 * lift, hjust = 0, vjust = 0,
    label = paste0(wrap_br(paste(least_pt$intervention, "in the UK")), "<br><b>Impact x1</b>"),
    size = 6, colour = "white", fill = hli_blue
  ) +
  # Annotation: the psychotherapy example
  annotate("segment", x = ex_pt$inv_rank - step_in, xend = ex_pt$inv_rank - 0.3, y = ex_pt$WBp1k, yend = ex_pt$WBp1k,
           colour = "white") +
  annotate(
    "richtext",
    x = ex_pt$inv_rank - step_in,
    y = ex_pt$WBp1k, hjust = 1,
    label = paste0("Psychotherapy in<br>low-income countries<br><b>Impact ", impact_x(ex_pt$WBp1k), "</b>"),
    size = 6, colour = "white", fill = hli_blue
  ) +
  # Annotation: the most cost-effective charity
  annotate("segment", x = most_pt$inv_rank - step_in, xend = most_pt$inv_rank - 0.3, y = most_pt$WBp1k, yend = most_pt$WBp1k,
           colour = "white") +
  annotate(
    "richtext",
    x = most_pt$inv_rank - step_in,
    y = most_pt$WBp1k, hjust = 1, vjust = 1,
    label = paste0(wrap_br(most_pt$intervention), "<br><b>Impact ", impact_x(most_pt$WBp1k), "</b>"),
    size = 6, colour = "white", fill = hli_blue
  ) +
  # Annotation: Lay vs Expert guess
  annotate("segment", x = most_pt$inv_rank + step_in, xend = most_pt$inv_rank + 0.3, y = lay_impact + lift, yend = lay_impact,
           colour = "white") +
  annotate(
    "point",
    x = most_pt$inv_rank,
    y = lay_impact,
    size = 4,
    shape = 21, fill = hli_blue, colour = "white", stroke = 1.5
  ) +
  annotate(
    "richtext",
    x = most_pt$inv_rank + step_in,
    y = lay_impact + lift, hjust = 0.5, vjust = 0,
    label = paste0("People think the best charity is<br><b>Impact x3</b>"),
    size = 6, colour = "white", fill = hli_blue
  ) +
  annotate("segment", x = most_pt$inv_rank + step_in, xend = most_pt$inv_rank + 0.3, y = expert_impact + lift, yend = expert_impact,
           colour = "white") +
  annotate(
    "point",
    x = most_pt$inv_rank,
    y = expert_impact,
    size = 4,
    shape = 21, fill = hli_blue, colour = "white", stroke = 1.5
  ) +
  annotate(
    "richtext",
    x = most_pt$inv_rank + step_in,
    y = expert_impact + lift, hjust = 0.5, vjust = 0,
    label = paste0("Experts think the best charity is<br><b>Impact x100</b>"),
    size = 6, colour = "white", fill = hli_blue
  ) +
  geom_point(aes(color = recommendation, shape = country_income_simple), size = 5) +
  theme_charts() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.line.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    plot.background  = element_rect(fill = hli_blue, colour = NA),
    panel.background = element_rect(fill = hli_blue, colour = NA),
    panel.grid.major.y = element_line(colour = "white", linetype = 1, linewidth = 0.3),
    axis.text  = element_text(size = 17, colour = "white"),
    axis.title = element_text(size = 18, colour = "white"),
    legend.position = "bottom",
    legend.justification = "center",
    legend.box = "horizontal",
    legend.background = element_rect(fill = hli_blue, colour = NA),
    legend.key = element_rect(fill = hli_blue, colour = NA),
    legend.title = element_text(size = 15, face = "bold", colour = "white"),
    legend.text  = element_text(size = 14, colour = "white"),
    legend.key.size = unit(1.5, "lines"),
  ) +
  guides(
    color = guide_legend(title.position = "top", nrow = 2),
    shape = guide_legend(title.position = "top", nrow = 1, override.aes = list(colour = "white"))
  ) +
  labs(x = "", y = "WELLBYs created per $1,000 donated")

# Save dark version
hli_double_save(
  filename_no_end = file.path(graph_dir, "charity_line_wbp1k_dark_simple"),
  plot = p_charity_line_dark_simple,
  width = 2000*1.5,
  height = 2000*1.5,
  units = "px",
  dpi = 300,
  set_svg_same_ratio = svg_ratio_setting,
  svg_title = paste0(
    "Line of ", n_ranks, " charities ranked by WELLBYs created per $1,000 donated, from ",
    least_cost_effective_charity, " (", fmt_wbp1k(lowest_WBp1k), ") to ", most_cost_effective_charity,
    " (", fmt_wbp1k(most_pt$WBp1k), ", ", impact_x(most_pt$WBp1k), "). People guess the best charity is 3 times ",
    "better than the least; experts guess 100 times."
  )
)

