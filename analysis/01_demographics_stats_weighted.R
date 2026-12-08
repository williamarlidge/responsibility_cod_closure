## ----------------------------------------------------------------------
## Weighted demographics and residency distribution (Section 3.1) and
## rating of the current state of the stock (Section 2.2)
## Respondents who answered the factor question (Q8; n = 631), wave 2 weights
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(weights)
library(Hmisc)

## Read main data
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Check that everyone who answered the actor question (Q9) also answered
## the factor question (Q8)
n_q8_total <- sum(dat$Q8check == 1, na.rm = TRUE)
n_q9_total <- sum(dat$Q9check == 1, na.rm = TRUE)
n_both     <- sum(dat$Q8check == 1 & dat$Q9check == 1, na.rm = TRUE)
n_q8_only  <- sum(dat$Q8check == 1 & (dat$Q9check == 0 | is.na(dat$Q9check)), na.rm = TRUE)
n_q9_only  <- sum(dat$Q9check == 1 & (dat$Q8check == 0 | is.na(dat$Q8check)), na.rm = TRUE)

cat("\nSample overlap between Q8 and Q9\n")
cat(sprintf("Total Q8 respondents: %d\n", n_q8_total))
cat(sprintf("Total Q9 respondents: %d\n", n_q9_total))
cat(sprintf("Respondents with both Q8 and Q9: %d\n", n_both))
cat(sprintf("Respondents with Q8 only (not Q9): %d\n", n_q8_only))
cat(sprintf("Respondents with Q9 only (not Q8): %d\n", n_q9_only))

## Filter to respondents who answered Q8 and add the survey weights
dat_analysis <- dat %>%
  filter(Q8check == 1) %>%
  mutate(weight = weights_Dieter_w2_alle)

## Create residency variable (residents live in a coastal federal state)
dat_analysis <- dat_analysis %>%
  mutate(
    resident = case_when(
      bund == 8 ~ 1,  ## Mecklenburg-Western Pomerania
      bund == 15 ~ 1, ## Schleswig-Holstein
      !is.na(bund) ~ 0,
      TRUE ~ NA_real_
    )
  )

## Add demographic variables
dat_demo <- dat_analysis %>%
  mutate(
    age = as.numeric(f_Q2A1),
    gender = E3,
    first_year = as.numeric(f_Q3_1A2),
    fishing_experience = ifelse(!is.na(first_year) & first_year <= 2024, 2024 - first_year, NA),
    fishing_days_baltic_cod_2024 = as.numeric(f_Q_19A7),
    fishing_days_baltic_cod_2023 = as.numeric(f_Q_19A8),
    fishing_days_baltic_cod_2019 = as.numeric(A_8aA1),
    angling_org_member = A_2
  )

## ----------------------------------------------------------------------
## Weighted statistics reported in the manuscript
## ----------------------------------------------------------------------

cat(sprintf("\nWeighted statistics (n=%d)\n\n", nrow(dat_analysis)))

## Share of resident and non-resident anglers
total_residents_weighted <- sum(dat_analysis$weight[dat_analysis$resident == 1], na.rm = TRUE)
total_nonresidents_weighted <- sum(dat_analysis$weight[dat_analysis$resident == 0], na.rm = TRUE)
resident_pct <- round(100 * total_residents_weighted / sum(dat_analysis$weight), 1)
nonresident_pct <- round(100 * total_nonresidents_weighted / sum(dat_analysis$weight), 1)

cat(sprintf("Resident anglers: %.1f%%\n", resident_pct))
cat(sprintf("Non-resident anglers: %.1f%%\n\n", nonresident_pct))

## Share of the two coastal federal states
mv_weighted <- sum(dat_analysis$weight[dat_analysis$bund == 8], na.rm = TRUE)
sh_weighted <- sum(dat_analysis$weight[dat_analysis$bund == 15], na.rm = TRUE)
mv_pct <- round(100 * mv_weighted / sum(dat_analysis$weight), 1)
sh_pct <- round(100 * sh_weighted / sum(dat_analysis$weight), 1)

cat(sprintf("Mecklenburg-Western Pomerania: %.1f%% of total sample\n", mv_pct))
cat(sprintf("Schleswig-Holstein: %.1f%% of total sample\n\n", sh_pct))

## Federal states that most non-resident anglers come from
state_weighted <- dat_analysis %>%
  filter(resident == 0) %>%
  group_by(bund) %>%
  summarise(n_weighted = sum(weight), .groups = "drop") %>%
  mutate(pct = round(100 * n_weighted / sum(dat_analysis$weight), 1)) %>%
  arrange(desc(n_weighted))

cat("Top non-resident states:\n")
cat(sprintf("  Saxony (bund=13): %.1f%%\n", state_weighted$pct[state_weighted$bund == 13]))
cat(sprintf("  Lower Saxony (bund=9): %.1f%%\n", state_weighted$pct[state_weighted$bund == 9]))
cat(sprintf("  North Rhine-Westphalia (bund=10): %.1f%%\n", state_weighted$pct[state_weighted$bund == 10]))
cat(sprintf("  Brandenburg (bund=4): %.1f%%\n", state_weighted$pct[state_weighted$bund == 4]))
cat(sprintf("  Hamburg (bund=6): %.1f%%\n", state_weighted$pct[state_weighted$bund == 6]))
cat(sprintf("  Berlin (bund=3): %.1f%%\n", state_weighted$pct[state_weighted$bund == 3]))
cat(sprintf("  Saxony-Anhalt (bund=14): %.1f%%\n\n", state_weighted$pct[state_weighted$bund == 14]))

## Gender and age of the whole sample
overall_male_pct <- round(100 * sum(dat_demo$weight[dat_demo$gender == 1], na.rm = TRUE) /
                            sum(dat_demo$weight[!is.na(dat_demo$gender)]), 1)
overall_age <- weighted.mean(dat_demo$age, dat_demo$weight, na.rm = TRUE)
overall_age_sd <- sqrt(wtd.var(dat_demo$age, dat_demo$weight, na.rm = TRUE))

cat(sprintf("Sample: %.1f%% male\n", overall_male_pct))
cat(sprintf("Average age: %.1f years (SD=%.1f)\n\n", overall_age, overall_age_sd))

## Cod fishing experience by residency
exp_res <- weighted.mean(dat_demo$fishing_experience[dat_demo$resident == 1],
                         dat_demo$weight[dat_demo$resident == 1], na.rm = TRUE)
exp_res_sd <- sqrt(wtd.var(dat_demo$fishing_experience[dat_demo$resident == 1],
                           dat_demo$weight[dat_demo$resident == 1], na.rm = TRUE))
exp_nonres <- weighted.mean(dat_demo$fishing_experience[dat_demo$resident == 0],
                            dat_demo$weight[dat_demo$resident == 0], na.rm = TRUE)
exp_nonres_sd <- sqrt(wtd.var(dat_demo$fishing_experience[dat_demo$resident == 0],
                              dat_demo$weight[dat_demo$resident == 0], na.rm = TRUE))

suppressWarnings({
  exp_test <- wtd.t.test(dat_demo$fishing_experience[dat_demo$resident == 0],
                         dat_demo$fishing_experience[dat_demo$resident == 1],
                         weight = dat_demo$weight[dat_demo$resident == 0],
                         weighty = dat_demo$weight[dat_demo$resident == 1])
})

cat(sprintf("Residents: %.1f years experience (SD=%.1f)\n", exp_res, exp_res_sd))
cat(sprintf("Non-residents: %.1f years experience (SD=%.1f)\n", exp_nonres, exp_nonres_sd))
cat(sprintf("Difference p=%.3f\n\n", exp_test$coefficients[3]))

## Age by residency
age_res <- weighted.mean(dat_demo$age[dat_demo$resident == 1],
                         dat_demo$weight[dat_demo$resident == 1], na.rm = TRUE)
age_nonres <- weighted.mean(dat_demo$age[dat_demo$resident == 0],
                            dat_demo$weight[dat_demo$resident == 0], na.rm = TRUE)

suppressWarnings({
  age_test <- wtd.t.test(dat_demo$age[dat_demo$resident == 0],
                         dat_demo$age[dat_demo$resident == 1],
                         weight = dat_demo$weight[dat_demo$resident == 0],
                         weighty = dat_demo$weight[dat_demo$resident == 1])
})

cat(sprintf("Non-residents: %.1f years old\n", age_nonres))
cat(sprintf("Residents: %.1f years old\n", age_res))
age_p_formatted <- ifelse(age_test$coefficients[3] < 0.001, "p<0.001", sprintf("p=%.3f", age_test$coefficients[3]))
cat(sprintf("Difference %s\n\n", age_p_formatted))

## Angling organisation membership by residency
member_res <- 100 * sum(dat_demo$weight[dat_demo$resident == 1 & dat_demo$angling_org_member == 1], na.rm = TRUE) /
  sum(dat_demo$weight[dat_demo$resident == 1 & !is.na(dat_demo$angling_org_member)])
member_nonres <- 100 * sum(dat_demo$weight[dat_demo$resident == 0 & dat_demo$angling_org_member == 1], na.rm = TRUE) /
  sum(dat_demo$weight[dat_demo$resident == 0 & !is.na(dat_demo$angling_org_member)])

## Weighted chi-square test for membership
member_chi <- wtd.chi.sq(dat_demo$angling_org_member, dat_demo$resident, weight = dat_demo$weight)
member_p <- member_chi["p.value"]

cat(sprintf("Non-residents: %.1f%% organisation members\n", member_nonres))
cat(sprintf("Residents: %.1f%% organisation members\n", member_res))
cat(sprintf("Difference p=%.3f\n\n", member_p))

## Baltic cod fishing days in 2019
days_2019_res <- weighted.mean(dat_demo$fishing_days_baltic_cod_2019[dat_demo$resident == 1],
                               dat_demo$weight[dat_demo$resident == 1], na.rm = TRUE)
days_2019_nonres <- weighted.mean(dat_demo$fishing_days_baltic_cod_2019[dat_demo$resident == 0],
                                  dat_demo$weight[dat_demo$resident == 0], na.rm = TRUE)

suppressWarnings({
  days_2019_test <- wtd.t.test(dat_demo$fishing_days_baltic_cod_2019[dat_demo$resident == 0],
                               dat_demo$fishing_days_baltic_cod_2019[dat_demo$resident == 1],
                               weight = dat_demo$weight[dat_demo$resident == 0],
                               weighty = dat_demo$weight[dat_demo$resident == 1])
})

cat("Baltic cod fishing days 2019:\n")
cat(sprintf("  Residents: %.1f days\n", days_2019_res))
cat(sprintf("  Non-residents: %.1f days\n", days_2019_nonres))
days_2019_p_formatted <- ifelse(days_2019_test$coefficients[3] < 0.001, "p<0.001", sprintf("p=%.3f", days_2019_test$coefficients[3]))
cat(sprintf("  Difference %s\n\n", days_2019_p_formatted))

## Baltic cod fishing days in 2023
days_2023_res <- weighted.mean(dat_demo$fishing_days_baltic_cod_2023[dat_demo$resident == 1],
                               dat_demo$weight[dat_demo$resident == 1], na.rm = TRUE)
days_2023_nonres <- weighted.mean(dat_demo$fishing_days_baltic_cod_2023[dat_demo$resident == 0],
                                  dat_demo$weight[dat_demo$resident == 0], na.rm = TRUE)

cat("Baltic cod fishing days 2023:\n")
cat(sprintf("  Residents: %.1f days\n", days_2023_res))
cat(sprintf("  Non-residents: %.1f days\n", days_2023_nonres))

## Baltic cod fishing days in 2024
days_2024_res <- weighted.mean(dat_demo$fishing_days_baltic_cod_2024[dat_demo$resident == 1],
                               dat_demo$weight[dat_demo$resident == 1], na.rm = TRUE)
days_2024_nonres <- weighted.mean(dat_demo$fishing_days_baltic_cod_2024[dat_demo$resident == 0],
                                  dat_demo$weight[dat_demo$resident == 0], na.rm = TRUE)

suppressWarnings({
  days_2024_test <- wtd.t.test(dat_demo$fishing_days_baltic_cod_2024[dat_demo$resident == 0],
                               dat_demo$fishing_days_baltic_cod_2024[dat_demo$resident == 1],
                               weight = dat_demo$weight[dat_demo$resident == 0],
                               weighty = dat_demo$weight[dat_demo$resident == 1])
})

cat("\nBaltic cod fishing days 2024:\n")
cat(sprintf("  Residents: %.1f days\n", days_2024_res))
cat(sprintf("  Non-residents: %.1f days\n", days_2024_nonres))
cat(sprintf("  Difference p=%.3f\n", days_2024_test$coefficients[3]))

## ----------------------------------------------------------------------
## Rating of the current state of the stock (Section 2.2)
## ----------------------------------------------------------------------

## Unweighted shares among the respondents flagged in B2check (n = 627).
## B2 is coded 1 = very good, 2 = good, 3 = neither good nor bad, 4 = bad,
## 5 = very bad, 6 = don't know
dat_state <- dat_analysis %>% filter(B2check == 1)

cat(sprintf("\nCurrent state of the stock (unweighted, n=%d)\n", nrow(dat_state)))
cat(sprintf("  Bad or very bad: %.1f%%\n", 100 * mean(dat_state$B2 %in% c(4, 5))))
cat(sprintf("  Good or very good: %.1f%%\n", 100 * mean(dat_state$B2 %in% c(1, 2))))

## End of script ##
