############################# BOOTSTRAPPING #############################

library(tidyverse)
library(dplyr)
library(ggplot2)
library(boot)
library(gt)


# Read dataset

final_data <- read.csv("./Data/Processed/armed_conflict_final_data.csv", header = TRUE)


########## QUIZ CODES ##########

# filter 2017 data only
final_data17 <- final_data |> group_by(year) |>
  filter(year==2017)

# Distribution of 2017 marternal mortality data
ggplot(data=final_data17, aes(x=maternal_mortality)) +
  geom_histogram(
    bins = 50,
    boundary = 0,
    fill = "steelblue",
    colour = "white"
  ) +
  labs(title = "Distribution of Maternal Mortality in 2017",
    y = "Number of Countries",
    x = "Maternal mortality/100,000 live births") +
  theme_minimal()

# how many countries missing maternal mortality variable in 2017? Ans = 3
final_data17 |> count(is.na(maternal_mortality))

# retain countries not missing maternal mortality data in 2017
final_matmort17 <- final_data17 |> filter(!(is.na(maternal_mortality)))

# Mean and median maternal mortality in 2017
final_matmort17 |> summarise(mean = round(mean(maternal_mortality), 2),
                          median = round(median(maternal_mortality), 2))


########## CLASS CODES ##########

# Checking for maternal mortality
final_data17 |>
  group_by(armed_conflict) |>
  summarise(n = n(),
            median.maternal_mortality = median(maternal_mortality, na.rm = T))


obs.med.diff <- median(final_data17[final_data17$armed_conflict == 1,]$maternal_mortality, na.rm = T) -
  median(final_data17[final_data17$armed_conflict == 0,]$maternal_mortality, na.rm = T)
obs.med.diff

# CI around difference in median for maternal mortality
get_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$maternal_mortality, sample_data$armed_conflict, FUN = median, na.rm = T)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}

bootout <- boot(final_data17, statistic = get_median_diff, strata = final_data17$armed_conflict, R = 1000)

quantile(bootout$t, probs = c(0.025, 0.975))


######### CLASS EXERCISE ##########

# CI around difference in median for infant, under-5 and neonatal mortality

# Function
outcomes <- c("Infant_mortality" = "infant_mortality", 
  "Under5_mortality" = "under5_mortality", 
  "Neonatal_mortality" = "neonatal_mortality")

get_median_diffs <- function(data, indices) {
  sample_data <- data[indices, ]

  vapply(outcomes, function(outcome) {
    group_meds <- tapply(sample_data[[outcome]], 
    sample_data$armed_conflict, 
    FUN = median, na.rm = T)

    meddiff <- group_meds[2] - group_meds[1]
    return(meddiff)
  }, numeric(1)
  )
}

# Bootstrap
set.seed(123)
bootouts <- boot(final_data17, 
  statistic = get_median_diffs, 
  strata = final_data17$armed_conflict, 
  R = 1000)

# CIs
ci <- apply(bootouts$t, 2, quantile,
  probs = c(0.025, 0.975), na.rm = T)

# CI table
ci_tab <- data.frame(
  outcome = outcomes,
  median_diff = unname(bootouts$t0),
  lower_95 = sprintf("%.2f", ci[1, ]),
  upper_95 = sprintf("%.2f", ci[2, ]),
  row.names = NULL
)

ci_tab

# Save pdf table
bootstrap_ci <- ci_tab |>
  gt() |>
  tab_header(title = "Median differences (95% CI) by armed conflict status for child mortality") |>
  tab_source_note(
    source_note = "Median differences are conflict minus no conflict."
  ) |>
  cols_label(
    outcome = "Outcome",
    median_diff = "Median difference",
    lower_95 = "95% CI lower",
    upper_95 = "95% CI upper"
  ) #|>
  #fmt_number(
   # columns = c(lower_95, upper_95),
    #decimals = 2
  #)

gtsave(
  bootstrap_ci,
  filename = "bootstrap_ci_child_mortality.pdf",
  path = "Report"
)

