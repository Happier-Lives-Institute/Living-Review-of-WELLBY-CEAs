#~############################################################################~#
# Report outputs ----
#~############################################################################~#

# What report.tex reads besides its own prose. Sourced from analysis_0_run.R on the
# living_review version only, so every number is from the published sample.

# Small counts are spelled out in prose
num_word <- function(n) {
  words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")
  ifelse(n >= 1 & n <= 10, words[pmax(n, 1)], format(n, big.mark = ","))
}

# Same rule as WBp1k_label: two decimals below 1, one above
fmt_WBp1k <- function(x) ifelse(x < 1, round_c(x, 2), round_c(x, 1))

#~=======================================================~=
## Numbers ----
#~=======================================================~=

# Zero, not an error, for an evaluator with no charity in the sample
n_of_evaluator <- function(ev) sum(living_review_data$evaluator == ev, na.rm = TRUE)

# The prose puts the name in brackets: "Pure Earth (Ghana)" would nest them
unbracket <- function(x) sub(" \\((.*)\\)$", ", \\1", x)

lmics <- living_review_data %>% filter(country_income_simple == "LMICs")
hics  <- living_review_data %>% filter(country_income_simple == "HICs")

# Figures quoted from the evaluations, one row each, as printed
report_numbers <- read_csv("data/report_numbers.csv", col_types = cols(.default = "c"))
quoted <- setNames(as.list(report_numbers$value),
                   mapply(tex_macro_name, report_numbers$section, report_numbers$name))
q <- function(section, name) parse_number(quoted[[tex_macro_name(section, name)]])

# Each charity's cost per WELLBY, as the appendix quotes it
cpwb <- living_review_data %>% filter(!is.na(CpWB))
sheet_cpwb <- c(
  setNames(as.list(scales::dollar(cpwb$CpWB, accuracy = 0.01)),
           paste0(vapply(cpwb$charity, tex_camel, character(1)), "CpWB")),
  setNames(as.list(scales::dollar(cpwb$CpWB, accuracy = 1)),
           paste0(vapply(cpwb$charity, tex_camel, character(1)), "CpWBRounded"))
)

# Worked from the quoted figures
donation <- q("main", "us_median_income") * q("main", "donation_share") / 100
worked <- list(
  mainDonationAmount         = scales::dollar(donation, accuracy = 0.01),
  mainDonationAmountPlain    = round_c(donation, 2),
  mainDonationEquivalent     = scales::dollar(donation * q("main", "best_to_average_multiplier"), accuracy = 1),
  tearfundCostComponentsSum  = scales::dollar(q("Tearfund", "direct_cost") + q("Tearfund", "volunteer_time_value") +
                                                q("Tearfund", "indirect_cost"), accuracy = 1),
  freeTwoBEngagedShare       = paste0(round(q("Free2B", "engagement_factor") * 100), "%"),
  freeTwoBReduction          = paste0(round((1 - q("Free2B", "engagement_factor")) * 100), "%")
)

# GiveDirectly against psychotherapy: the range across the two psychotherapy charities,
# their cost per person and how many times GiveDirectly's WELLBYs per $1,000 they give
psy_cost  <- c(q("Friendship Bench", "cost_per_person"), q("StrongMinds", "cost_per_person"))
wbp1k_of  <- function(name) living_review_data$WBp1k[living_review_data$charity == name]
psy_times <- c(wbp1k_of("Friendship Bench"), wbp1k_of("StrongMinds")) / wbp1k_of("GiveDirectly")
worked <- c(worked, list(
  giveDirectlyPsychotherapyCostMin  = scales::dollar(min(psy_cost), accuracy = 0.01),
  giveDirectlyPsychotherapyCostMax  = scales::dollar(max(psy_cost), accuracy = 0.01),
  giveDirectlyPsychotherapyTimesMin = round(min(psy_times)),
  giveDirectlyPsychotherapyTimesMax = round(max(psy_times))
))

write_tex_macros(c(quoted, sheet_cpwb, worked, list(
  nCEAs           = nrow(living_review_data),
  nEvaluators     = n_distinct(living_review_data$evaluator),
  nEvaluatorsWord = num_word(n_distinct(living_review_data$evaluator)),
  nHLI            = n_of_evaluator("Happier Lives Institute"),
  nSoL            = n_of_evaluator("State of Life"),
  nPBE            = n_of_evaluator("Pro Bono Economics"),
  nKrekel         = n_of_evaluator("Krekel and colleagues"),
  mostCharity     = unbracket(most_cost_effective_charity),
  mostCpWB        = scales::dollar(most_cost_effective_row$CpWB, accuracy = 0.01),
  mostWBpk        = fmt_WBp1k(most_cost_effective_row$WBp1k),
  leastCharity    = unbracket(least_cost_effective_charity),
  leastCpWB       = scales::dollar(least_cost_effective_row$CpWB, accuracy = 0.01),
  leastWBpk       = fmt_WBp1k(least_cost_effective_row$WBp1k),
  nLMICsWord      = num_word(nrow(lmics)),
  nHICs           = nrow(hics),
  lmicCpWB        = scales::dollar(geom_mean(lmics$CpWB), accuracy = 1),
  hicCpWB         = scales::dollar(geom_mean(hics$CpWB), accuracy = 1)
)), "report/numbers.tex")

#~=======================================================~=
## Table 1 ----
#~=======================================================~=

# table_data is built by analysis_6_table.R
write_tex_table(
  table_data,
  "report/tables/table_1.tex",
  caption = "Details about the charities and BOTECs.",
  label = "1",
  number = "Table 1",
  note = paste(
    "Country income: LMICs = low- and middle-income countries; HIC = high-income country.",
    "WBp1k = WELLBYs created per \\$1,000 donated. CpWB = cost per WELLBY."
  ),
  landscape = TRUE,
  long = TRUE,
  font_size = "\\scriptsize",
  col_sep = "3pt",
  row_stretch = 0.9,
  column_widths = c("2.2cm", "3.1cm", NA, NA, "1.3cm", "1.2cm", "1.2cm", "1cm",
                    "2.9cm", "1.4cm", "1.3cm", "1.4cm", "1.9cm")
)
