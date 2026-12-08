## ----------------------------------------------------------------------
## Replication of the post-stratification weights (second survey wave of
## cod anglers)
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------
## The analysis scripts read the survey weights from the data file
## (column weights_Dieter_w2_alle) and do not recompute them. This script
## documents how those weights were produced and re-derives them from the
## data file alone, so the weighting is reproducible without external files.
##
## Method: iterative proportional fitting (raking) with the R package
## 'autumn' (Rudkin; https://github.com/aaronrudkin/autumn), default settings
## (maximum weight 5), on the 653 respondents with complete weighting data,
## calibrating 11 variables to population benchmarks from the 2014/15
## telephone survey of German marine anglers (Weltersbach et al.). The
## benchmark distributions are embedded below as proportions, at the category
## resolution used for weighting (see Supplementary Materials S1):
##   age in three bands, gender, education in four levels, federal state in
##   three regional groups, 2019 angling days in Germany in six bands, club
##   membership, and the five centrality items each collapsed to
##   disagree (1-2) / neither (3) / agree (4-5).
##
## Part 1 checks that the stored weights reproduce the benchmarks.
## Part 2 re-runs the raking (requires 'autumn') and compares the result
## with the stored weights.
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(weights)

## Benchmark distributions (proportions; telephone survey, weighted)
targets <- list(
  centr2_1 = c(`1_2` = 0.4369883651, `3` = 0.0934999036, `4_5` = 0.4695117312),
  centr2_2 = c(`1_2` = 0.3853042897, `3` = 0.1351095485, `4_5` = 0.4795861619),
  centr2_3 = c(`1_2` = 0.5267983169, `3` = 0.1453219358, `4_5` = 0.3278797473),
  centr2_4 = c(`1_2` = 0.3666749373, `3` = 0.1151850255, `4_5` = 0.5181400372),
  centr2_5 = c(`1_2` = 0.4012665978, `3` = 0.1146214856, `4_5` = 0.4841119165),
  BL = c(`Andere` = 0.3664698036, `Ostseeanrainer` = 0.3453901646, `Ostseenahe` = 0.2881400318),
  Schule = c(`1` = 0.1131432307, `2` = 0.4401308384, `3` = 0.4420782899, `5` = 0.0046476410),
  Alter = c(`31 bis 50` = 0.3559312542, `bis 30` = 0.0851297012, `ueber 50` = 0.5589390446),
  Geschlecht = c(`1` = 0.9513602006, `2` = 0.0486397994),
  Angeltage = c(`11 bis 20` = 0.2197801023, `21 bis 30` = 0.1536351029, `31 bis 50` = 0.2115335862,
                `51 bis 100` = 0.1489233369, `bis 10` = 0.2052813054, `ueber 100` = 0.0608465663),
  Angelverein = c(`0` = 0.4288018913, `1` = 0.5711981087)
)

## Read main data and keep the 653 respondents who carry a weight
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv")) %>%
  filter(!is.na(weights_Dieter_w2_alle))

## Federal state abbreviations, in the order of the codes in 'bund'
state_code <- c("BW", "BY", "BE", "BB", "BR", "HH", "HE", "MV", "NI", "NW", "RP", "RP", "SN", "ST", "SH", "TH")

## Collapse a five-point item to disagree (1-2), neither (3), agree (4-5)
tri <- function(x) {
  case_when(
    x %in% c(1, 2) ~ "1_2",
    x == 3 ~ "3",
    x %in% c(4, 5) ~ "4_5"
  )
}

## Create the weighting variables at the category resolution of the
## benchmarks (variable and category names as in the original weighting)
dat <- dat %>%
  mutate(
    centr2_1 = tri(A_5A1_1),
    centr2_2 = tri(A_5A3_1),
    centr2_3 = tri(A_5A4_1),
    centr2_4 = tri(A_5A5_1),
    centr2_5 = tri(A_5A6_1),
    BL = case_when(
      state_code[bund] %in% c("MV", "SH") ~ "Ostseeanrainer",
      state_code[bund] %in% c("BB", "BR", "BE", "NI", "HH", "ST") ~ "Ostseenahe",
      TRUE ~ "Andere"
    ),
    Schule = case_when(
      E7 %in% c(1, 2) ~ 1,
      E7 %in% c(3, 4) ~ 2,
      E7 %in% c(5, 6, 7) ~ 3,
      is.na(E7) ~ 5
    ),
    Alter = case_when(
      S1A1 <= 30 ~ "bis 30",
      S1A1 %in% 31:50 ~ "31 bis 50",
      S1A1 > 50 ~ "ueber 50"
    ),
    Geschlecht = E3,
    Angeltage = case_when(
      A_8A1 < 10 ~ "bis 10",
      A_8A1 %in% 11:20 ~ "11 bis 20",
      A_8A1 %in% 21:30 ~ "21 bis 30",
      A_8A1 %in% 31:50 ~ "31 bis 50",
      A_8A1 %in% 51:100 ~ "51 bis 100",
      A_8A1 > 100 ~ "ueber 100"
    ),
    Angelverein = ifelse(A_2 == 1, 1, 0)
  )
cat(sprintf("Respondents with weights: %d\n", nrow(dat)))

## ----------------------------------------------------------------------
## Part 1: do the stored weights reproduce the benchmarks?
## ----------------------------------------------------------------------

cat("\nWeighted sample vs benchmark (percentage points)\n")
maxdev <- 0
for(v in names(targets)) {
  got <- wpct(dat[[v]], weight = dat$weights_Dieter_w2_alle)
  tg <- targets[[v]]
  cats <- names(tg)
  dev <- 100 * (as.numeric(got[cats]) - as.numeric(tg))
  dev[is.na(dev)] <- 0
  maxdev <- max(maxdev, abs(dev))
  cat(sprintf("  %-12s max |deviation| = %.2f pp\n", v, max(abs(dev))))
}
cat(sprintf("Largest deviation across all 11 variables: %.2f percentage points\n", maxdev))

## ----------------------------------------------------------------------
## Part 2: re-derive the weights by raking (needs the 'autumn' package)
## ----------------------------------------------------------------------

if(requireNamespace("autumn", quietly = TRUE)) {

  ## Rake with the default settings (maximum weight 5)
  raked <- autumn::harvest(dat, target = targets)
  wcol <- if(".weights_autumn" %in% names(raked)) ".weights_autumn" else "weights"

  ## Compare with the stored weights
  d <- abs(raked[[wcol]] - raked$weights_Dieter_w2_alle)
  cat("\nRe-derived vs stored weights\n")
  cat(sprintf("  n = %d | correlation = %.6f | max |difference| = %.2e | mean weight = %.4f | max weight = %.3f\n",
              nrow(raked), cor(raked[[wcol]], raked$weights_Dieter_w2_alle), max(d), mean(raked[[wcol]]), max(raked[[wcol]])))
  if(max(d) < 1e-6) {
    cat("  The stored weights are reproduced exactly.\n")
  } else {
    cat("  Warning: re-derived weights differ from the stored weights.\n")
  }

} else {
  cat("\nPackage 'autumn' is not installed; Part 2 skipped. Install with remotes::install_github(\"aaronrudkin/autumn\").\n")
}

## End of script ##
