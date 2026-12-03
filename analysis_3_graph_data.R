#~############################################################################~#
# Prepare the graph data ----
#~############################################################################~#

# Create the charity labels
living_review_data <- living_review_data %>%
  mutate(
    income_label = ifelse(
      country_income_simple == "HICs",
      "<span style='color:#0072B2'>(HIC)</span>",
      "<span style='color:#E69F00'>(LMIC)</span>"
    ),
    charity_label = paste0(
      "<b>",charity,"</b>",
      " <span style='font-size:8.5pt'>[", intervention, "]</span> ", income_label
    ),
    charity_label_living = paste0(
      "<b>", charity, "</b> ", income_label,
      "<br><span style='font-size:8pt'>[", intervention, "]</span>"
    ),
    WBp1k_label = ifelse(
      WBp1k < 1, paste0(" ", round_c(WBp1k, 2)),
      paste0(" ", round_c(WBp1k, 1))
    )
  )

living_review_data_in_sample <- living_review_data %>% 
  filter(publication_status == "Published")

# The most/least cost-effective charity is always taken from the published sample
most_cost_effective_row <- living_review_data_in_sample %>%
  slice_max(WBp1k, n = 1, with_ties = FALSE)
least_cost_effective_row <- living_review_data_in_sample %>%
  slice_min(WBp1k, n = 1, with_ties = FALSE)

most_cost_effective_charity  <- most_cost_effective_row$charity
least_cost_effective_charity <- least_cost_effective_row$charity

# Labels for the two single-charity groups in the comparison plots.
label_most  <- paste0("Most cost-effective charity\nin sample (", most_cost_effective_charity, ")")
label_least <- paste0("Least cost-effective\ncharity in sample\n(", least_cost_effective_charity, ")")

# The groups compared, each with a role the charts key on. A version with the WHR
# chapter's BOTECs (Guide Dogs UK, homelessness) shows them as a group of their own,
# kept out of the UK charities' average.
botec_status <- "BOTEC for WHR chapter"
has_botecs   <- any(living_review_data$publication_status == botec_status)

group_mean <- function(dat, group, label) {
  dat %>% summarise(group = group, charity = label,
                    CpWB = geom_mean(CpWB, na.rm = T), WBp1k = geom_mean(WBp1k, na.rm = T))
}
one_charity <- function(name, group, label) {
  living_review_data %>% filter(charity == name) %>%
    transmute(group = group, charity = label, CpWB, WBp1k)
}

data_comparison <- bind_rows(
  living_review_data %>% mutate(rank = rank(CpWB, ties.method = "first")) %>%
    filter(rank < 6) %>% group_mean("top5", "Top 5 charities"),
  one_charity(most_cost_effective_charity, "most", label_most),
  one_charity(least_cost_effective_charity, "least", label_least),
  living_review_data %>% filter(country_income_simple == "HICs", publication_status != botec_status) %>%
    group_mean("hics", if (has_botecs) "Charities operating in HICs (UK)\nnot counting Guide Dogs UK\nand homelessness BOTECs"
                       else "Charities operating in HICs (UK)"),
  living_review_data %>% filter(country_income_simple == "LMICs") %>%
    group_mean("lmics", "Charities operating in LMICs"),
  if (has_botecs) living_review_data %>% filter(publication_status == botec_status) %>%
    group_mean("botecs", "BOTECs of Guide Dogs UK\nand homelessness\nfor the WHR chapter")
) %>% arrange(CpWB)

#~############################################################################~#
# Plot settings ----
#~############################################################################~#

# Worked out from the version's data, so a new charity needs no retuning

# Rounds up to 1, 1.5, 2, 2.5, 3, 5 or 7.5 times a power of ten
nice_up <- function(x) {
  mag <- 10^floor(log10(x))
  mag * c(1, 1.5, 2, 2.5, 3, 5, 7.5, 10)[which(x / mag <= c(1, 1.5, 2, 2.5, 3, 5, 7.5, 10))[1]]
}

max_CpWB <- max(living_review_data$CpWB, na.rm = TRUE)

# About 3.5 ticks up to the costliest charity
current_settings$breaks_x_CpWB <- nice_up(max_CpWB / 3.5)
# 35% past the costliest charity leaves room for its "$" label, rounded up to half a tick
current_settings$max_x_CpWB <- ceiling(1.35 * max_CpWB / (current_settings$breaks_x_CpWB / 2)) *
  current_settings$breaks_x_CpWB / 2

# The WELLBYs dot plots: pretty() ticks to just past the best charity (wbp1k_axis)
axis_WBp1k <- wbp1k_axis(living_review_data$WBp1k)
current_settings$max_x_WBp1k    <- axis_WBp1k$max
current_settings$breaks_x_WBp1k <- axis_WBp1k$step

# The evaluator charts: pretty() ticks over the charities' range
breaks_ev_CpWB  <- pretty(c(0, max_CpWB))
breaks_ev_WBp1k <- pretty(c(0, max(living_review_data$WBp1k, na.rm = TRUE)))
current_settings$max_x_evaluators_CpWB     <- max(breaks_ev_CpWB)
current_settings$breaks_x_evaluators_CpWB  <- diff(breaks_ev_CpWB)[1]
current_settings$max_x_evaluators_WBp1k    <- max(breaks_ev_WBp1k)
current_settings$breaks_x_evaluators_WBp1k <- diff(breaks_ev_WBp1k)[1]

# 300 px per bar beyond two
current_settings$comparison_height <- 300 * (nrow(data_comparison) - 2)
