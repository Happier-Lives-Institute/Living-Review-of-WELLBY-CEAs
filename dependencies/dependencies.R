#~############################################################################~#
# Dependencies ----
#~############################################################################~#

# Clean
rm(list=ls())

# Set random seed for reproducibility
set.seed(123)

# Libraries
library(cowplot)
library(readr)
library(tidyverse)
library(magrittr)
library(ggpattern)
library(RColorBrewer)
library(patchwork)
library(ggtext)
library(lubridate)
library(flextable)
library(googlesheets4)

# get rid of summarise messages
options(dplyr.summarise.inform = FALSE)

# Load custom functions.
# For basic functions
source("dependencies/functions_basic.R")
# For reporting functions
source("dependencies/functions_reporting.R")
# Custom themes and styles
source("dependencies/functions_styles.R")
# Font, sizes, colours and legend shared by every chart
source("dependencies/chart_style.R")
# For numbers.tex and tables/ (report.tex)
source("dependencies/functions_tex.R")
# For report.pdf
source("dependencies/functions_report.R")

# Get geometric mean
geom_mean <- function(x, na.rm = TRUE) {
  if (any(x <= 0, na.rm = TRUE)) stop("all values must be positive")
  exp(mean(log(x), na.rm = na.rm))
}

# pull a variable for a comparison group, by its role (data_comparison$group)
cmp <- function(role, var) {
  data_comparison %>% filter(group == role) %>% pull({{ var }})
}
