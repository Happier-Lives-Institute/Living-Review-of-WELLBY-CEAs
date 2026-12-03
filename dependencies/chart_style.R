#~############################################################################~#
# Chart style ----
#~############################################################################~#

# Shared by every graph, so the same role (axis text, value labels, legend) has the
# same look in every chart

#~=======================================================~=
## Font ----
#~=======================================================~=

# Charts are in Montserrat, the website's font. Registered from its single-weight
# files: R reads the variable-font file as Thin, which would make bold labels thin.
if (!"Montserrat HLI" %in% systemfonts::registry_fonts()$family) {
  mont <- systemfonts::system_fonts()
  mont_file <- function(style) {
    mont$path[mont$family == "Montserrat" & mont$style == style & !grepl("Variable", mont$path)][1]
  }
  systemfonts::register_font("Montserrat HLI",
    plain = mont_file("Regular"), bold = mont_file("Bold"),
    italic = mont_file("Italic"), bolditalic = mont_file("Bold Italic"))
}
# Text layers ignore the theme
theme_set(theme_get() + theme(text = element_text(family = "Montserrat HLI")))
update_geom_defaults("text",  list(family = "Montserrat HLI"))
update_geom_defaults("label", list(family = "Montserrat HLI"))
update_geom_defaults(ggtext::GeomRichText, list(family = "Montserrat HLI"))

#~=======================================================~=
## Sizes ----
#~=======================================================~=

axis_text_size    <- 10.5  # pt
axis_title_size   <- 12    # pt
legend_text_size  <- 9.5   # pt
legend_title_size <- 10.5  # pt
value_size        <- 3.6   # mm, the value at the end of a bar or dot
ratio_size        <- 3.5   # mm, the bold "×" labels

theme_charts <- function() {
  theme_hli_wbg(
    axis_title_size = axis_title_size, axis_text_size = axis_text_size,
    legend_title_size = legend_title_size, legend_text_size = legend_text_size
  ) +
    theme(text = element_text(family = "Montserrat HLI"))
}

#~=======================================================~=
## Measuring ----
#~=======================================================~=

# Size of a plot's panel in inches, drawn at the given size
panel_inches <- function(p, width, height) {
  ragg::agg_png(tempfile(fileext = ".png"), width = width, height = height, units = "in", res = 72)
  on.exit(dev.off())
  g <- ggplotGrob(p)
  c(w = width - sum(grid::convertWidth(g$widths, "in", valueOnly = TRUE)),
    h = height - sum(grid::convertHeight(g$heights, "in", valueOnly = TRUE)))
}

# Width of text in inches, in the charts' font
text_inches <- function(x, size_mm, bold = FALSE) {
  systemfonts::string_width(x, family = "Montserrat HLI", size = size_mm * .pt, bold = bold, res = 72) / 72
}

# Dots get padding on both sides; bars start at zero, so only on the right
dot_expand <- expansion(mult = c(0.02, 0.06))
bar_expand <- expansion(mult = c(0, 0.05))

#~=======================================================~=
## Evaluators and depth ----
#~=======================================================~=

evaluator_colours <- c(
  "State of Life"             = "#F4C430"
  , "Krekel and colleagues"   = "#CD5C5C"
  , "Pro Bono Economics"      = "#73937e"
  , "Happier Lives Institute" = "#2361b7"
)
evaluator_color_scale <- scale_color_manual(name = "Evaluator", values = evaluator_colours)

depth_size_range <- c(1, 6)  # mm, scale_size's default, written out for dot_plot()
depth_size_scale <- scale_size_continuous(
  name = "Depth of analysis",
  range = depth_size_range,
  breaks = c(1, 2, 4),
  labels = c("Shallow", "Medium", "In-depth"),
  guide = "legend"
)

#~=======================================================~=
## Legend ----
#~=======================================================~=

# Gap between a dot plot's legend box and the panel's edge, as a share of its width
legend_inset <- 0.04

# The legend box of a dot plot: "bottom right" or "top right" inside the panel, wherever
# the shortest bars leave room, or "outside right" when the chart has too few rows for it
dotplot_legend <- function(corner = c("bottom right", "top right", "outside right")) {
  corner <- match.arg(corner)
  if (corner == "outside right") {
    return(theme(
      axis.text.y = ggtext::element_markdown(size = axis_text_size),
      legend.position = "right",
      legend.box.background = element_rect(fill = "transparent", color = "black"),
      legend.box.margin = margin(6, 8, 6, 8),
      legend.box.just = "left"
    ))
  }
  y <- if (corner == "top right") 1 else 0
  theme(
    axis.text.y = ggtext::element_markdown(size = axis_text_size),
    legend.position = "inside",
    legend.position.inside = c(1 - legend_inset, if (y == 1) 1 - legend_inset else legend_inset),
    legend.justification.inside = c(1, y),
    legend.box.background = element_rect(fill = "transparent", color = "black"),
    legend.box.margin = margin(6, 8, 6, 8),
    legend.box.just = "left"
  )
}

# LMIC/HIC note, a legend entry of its own so the legend box sizes itself around it.
# richtext_grob() measures its words when built, on the open device; under Rscript that
# is pdf(NULL), which has no Montserrat, so a ragg device (which knows the registered
# fonts) is open while it is built.
income_note_label <- paste0(
  "<span style='color:#E69F00'>(LMIC)</span> operates in low- or<br>",
  "middle-income countries<br><br>",
  "<span style='color:#0072B2'>(HIC)</span> operates in<br>high-income countries"
)

income_note_guide <- function() {
  ragg::agg_png(tempfile(fileext = ".png"))
  on.exit(dev.off())
  guide_custom(
    gridtext::richtext_grob(
      income_note_label, x = 0, hjust = 0,
      gp = grid::gpar(fontfamily = "Montserrat HLI", fontsize = legend_text_size)
    ),
    order = 3
  )
}

# The three legend entries of a dot plot, in order
dotplot_guides <- function(note = TRUE) {
  entries <- list(
    color = guide_legend(override.aes = list(size = 5), order = 1),
    size  = guide_legend(order = 2)
  )
  if (note) entries$custom <- income_note_guide()
  do.call(guides, entries)
}

#~=======================================================~=
## Dot plots ----
#~=======================================================~=

# Axis for WELLBYs per $1,000: pretty() ticks over 0 to 10% past the largest value
wbp1k_axis <- function(x) {
  ticks <- pretty(c(0, 1.1 * max(x, na.rm = TRUE)))
  list(max = max(ticks), step = diff(ticks)[1])
}

recommendation_color_scale <- scale_color_manual(
  name = "Recommendation level",
  values = c(
    "Top Charity"               = "#1c5fb8",
    "Promising Charity"         = "#fc9736",
    "Honourable Mention"        = "#ffe655",
    "Not Currently Recommended" = "#b4c3cb"
  ),
  limits = c("Top Charity", "Promising Charity", "Honourable Mention", "Not Currently Recommended")
)

# Value labels: WELLBYs to two decimals below 1, one above; costs in dollars
fmt_wbp1k <- function(x) ifelse(x < 1, round_c(x, 2), round_c(x, 1))

# Height of a dot plot: 75 px a row
dot_height <- function(n) max(75 * n, 900)

# A dot plot of charities: a line from zero to each value, a dot sized by depth of
# analysis and coloured by evaluator (or recommendation), the value at its end, and the legend in the
# corner the shortest bars leave free
dot_plot <- function(data, value, sign, label, x_title, x_max, x_step, corner,
                     x_labels = waiver(), y_label = "charity_label", note = TRUE,
                     colour = "evaluator", colour_scale = evaluator_color_scale,
                     line_width = 1, width = 10, height = dot_height(nrow(data)) / 300) {
  data$y <- reorder(data[[y_label]], sign * data[[value]])
  base <- ggplot(data, aes(y = y, x = .data[[value]], color = .data[[colour]])) +
    geom_segment(aes(x = 0, xend = .data[[value]], yend = y), linewidth = line_width, show.legend = FALSE) +
    geom_point(aes(size = depth_of_analysis_num)) +
    coord_cartesian(xlim = c(0, x_max)) +
    scale_x_continuous(labels = x_labels, breaks = seq(0, x_max, x_step), expand = dot_expand) +
    theme_charts() +
    ylab("") +
    xlab(x_title) +
    colour_scale +
    depth_size_scale +
    dotplot_legend(corner) +
    dotplot_guides(note)

  # Each value starts a fixed gap past the edge of its own dot, whatever the dot's size:
  # the dot's size as scale_size draws it (area-scaled over the data's depths), and the
  # panel measured at the saved size to turn inches into data units
  depth  <- data$depth_of_analysis_num
  dot_mm <- scales::area_pal(depth_size_range)(scales::rescale(depth, from = range(depth, na.rm = TRUE)))
  pin    <- panel_inches(base, width, height)
  per_in <- x_max * (1 + sum(dot_expand[c(1, 3)])) / pin[["w"]]
  data$label_x <- data[[value]] + (dot_mm / 2 / 25.4 + 0.04) * per_in
  data$label   <- label(data[[value]])

  base + geom_text(data = data, aes(x = label_x, label = label), hjust = 0, color = "black", size = value_size)
}

