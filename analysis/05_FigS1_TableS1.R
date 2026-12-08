## ----------------------------------------------------------------------
## Figure S1 and Table S1 – distribution of the survey weights and
## comparison of the unweighted and weighted samples
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(weights)
library(flextable)
library(officer)

## Read main data
dorsch_data <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Keep cod anglers with a survey weight
dorsch_weighted <- dorsch_data %>%
  filter(Sample_CR == 1, f_Q1 %in% 1:4) %>%
  rename(weights = weights_Dieter_w2_alle) %>%
  filter(!is.na(weights))

## Create the categories used for each weighting dimension
dorsch_weighted <- dorsch_weighted %>%
  mutate(
    Centr_1 = A_5A1_1,
    Centr_2 = A_5A3_1,
    Centr_3 = A_5A4_1,
    Centr_4 = A_5A5_1,
    Centr_5 = A_5A6_1,
    Bundesland = case_when(
      bund == 1 ~ "BW",
      bund == 2 ~ "BY",
      bund == 3 ~ "BE",
      bund == 4 ~ "BB",
      bund == 5 ~ "BR",
      bund == 6 ~ "HH",
      bund == 7 ~ "HE",
      bund == 8 ~ "MV",
      bund == 9 ~ "NI",
      bund == 10 ~ "NW",
      bund == 11 ~ "RP",
      bund == 12 ~ "RP",
      bund == 13 ~ "SN",
      bund == 14 ~ "ST",
      bund == 15 ~ "SH",
      bund == 16 ~ "TH"
    ),
    Schule = case_when(
      E7 == 1 ~ "0",
      E7 == 2 ~ "1",
      E7 %in% c(3, 4) ~ "2",
      E7 %in% c(5, 6, 7) ~ "3",
      is.na(E7) ~ "5"
    ),
    Alter = case_when(
      S1A1 < 20 ~ "≤20",
      S1A1 %in% 21:30 ~ "21-30",
      S1A1 %in% 31:40 ~ "31-40",
      S1A1 %in% 41:50 ~ "41-50",
      S1A1 %in% 51:60 ~ "51-60",
      S1A1 > 60 ~ ">60"
    ),
    Geschlecht = case_when(
      E3 == 1 ~ "1",
      E3 == 2 ~ "2"
    ),
    Angeltage = case_when(
      A_8A1 < 10 ~ "≤10",
      A_8A1 %in% 11:20 ~ "11-20",
      A_8A1 %in% 21:30 ~ "21-30",
      A_8A1 %in% 31:50 ~ "31-50",
      A_8A1 %in% 51:100 ~ "51-100",
      A_8A1 > 100 ~ ">100"
    ),
    Angelverein = case_when(
      A_2 == 1 ~ "1",
      A_2 == 2 ~ "0"
    ),
    Skill = case_when(
      A_5A7_1 %in% c(1, 2) ~ "Below average",
      A_5A7_1 == 3 ~ "Average",
      A_5A7_1 %in% c(4, 5) ~ "Above average"
    )
  )

## Compare the unweighted and weighted distribution of one dimension
create_comparison <- function(variable, var_name, label_map = NULL, dim_order = NULL) {

  ## Unweighted percentages
  unweighted <- dorsch_weighted %>%
    count(!!sym(variable)) %>%
    mutate(pct_unweighted = n / sum(n) * 100, category = as.character(!!sym(variable))) %>%
    select(category, pct_unweighted)

  ## Weighted percentages
  weighted_dist <- wpct(dorsch_weighted[[variable]], weight = dorsch_weighted$weights)
  weighted <- tibble(category = names(weighted_dist), pct_weighted = as.numeric(weighted_dist) * 100)

  comparison <- left_join(unweighted, weighted, by = "category") %>%
    mutate(dimension = var_name, dim_order = if_else(is.null(dim_order), 99, dim_order)) %>%
    select(dimension, dim_order, category, pct_unweighted, pct_weighted)

  ## Replace category codes with labels where supplied
  if (!is.null(label_map)) {
    lookup <- tibble(old = names(label_map), new = unname(label_map))
    comparison <- comparison %>%
      left_join(lookup, by = c("category" = "old")) %>%
      mutate(category = if_else(is.na(new), category, new)) %>%
      select(-new)
  }
  return(comparison)
}

## Category labels
likert_labels <- c(
  "1" = "1=Strongly disagree",
  "2" = "2=Somewhat disagree",
  "3" = "3=Neither agree nor disagree",
  "4" = "4=Somewhat agree",
  "5" = "5=Strongly agree"
)
gender_labels <- c("1" = "Male", "2" = "Female")
edu_labels <- c(
  "0" = "No qualification",
  "1" = "Lower secondary",
  "2" = "Upper secondary",
  "3" = "Vocational training",
  "5" = "University degree"
)
club_labels <- c("0" = "No", "1" = "Yes")

## Create the comparison for each dimension. The centrality items are
## translated from the German questionnaire
comparison_list <- list(
  create_comparison("Alter", "Age", dim_order = 1),
  create_comparison("Geschlecht", "Gender", gender_labels, dim_order = 2),
  create_comparison("Schule", "Education", edu_labels, dim_order = 5),
  create_comparison("Bundesland", "Federal state", dim_order = 6),
  create_comparison("Angeltage", "Annual fishing days", dim_order = 3),
  create_comparison("Angelverein", "Club membership", club_labels, dim_order = 4),
  create_comparison(
    "Centr_1",
    "Fishing centrality to lifestyle Q1: \"A large part of my life revolves around fishing\"",
    likert_labels, dim_order = 7.1
  ),
  create_comparison(
    "Centr_2",
    "Fishing centrality to lifestyle Q2: \"Other hobbies don't interest me as much as fishing\"",
    likert_labels, dim_order = 7.2
  ),
  create_comparison(
    "Centr_3",
    "Fishing centrality to lifestyle Q3: \"If I couldn't fish, I wouldn't know what else to do\"",
    likert_labels, dim_order = 7.3
  ),
  create_comparison(
    "Centr_4",
    "Fishing centrality to lifestyle Q4: \"I would describe myself as a fishing expert\"",
    likert_labels, dim_order = 7.4
  ),
  create_comparison(
    "Centr_5",
    "Fishing centrality to lifestyle Q5: \"Most of my friends are also involved with fishing\"",
    likert_labels, dim_order = 7.5
  )
)

## Combine all comparisons and calculate the difference in percentage points
full_comparison <- bind_rows(comparison_list) %>%
  mutate(
    difference = pct_weighted - pct_unweighted,
    pct_unweighted = round(pct_unweighted, 1),
    pct_weighted = round(pct_weighted, 1),
    difference = round(difference, 1)
  )

## Order the dimensions and the categories within each dimension
comparison_table <- full_comparison %>%
  filter(!is.na(pct_weighted)) %>%
  mutate(category_order = case_when(
    category == "1=Strongly disagree" ~ 1,
    category == "2=Somewhat disagree" ~ 2,
    category == "3=Neither agree nor disagree" ~ 3,
    category == "4=Somewhat agree" ~ 4,
    category == "5=Strongly agree" ~ 5,
    category == "≤20" ~ 1,
    category == "21-30" ~ 2,
    category == "31-40" ~ 3,
    category == "41-50" ~ 4,
    category == "51-60" ~ 5,
    category == ">60" ~ 6,
    category == "≤10" ~ 1,
    category == "11-20" ~ 2,
    category == "21-30" ~ 3,
    category == "31-50" ~ 4,
    category == "51-100" ~ 5,
    category == ">100" ~ 6,
    TRUE ~ as.numeric(category)
  )) %>%
  arrange(dim_order, category_order) %>%
  select(
    `Individual respondent characteristic/variable` = dimension,
    Category = category,
    `Unweighted sample (%)` = pct_unweighted,
    `Weighted sample (%)` = pct_weighted,
    `Difference (pp)` = difference
  )

## Rows where a new dimension starts, used to place the horizontal lines
dimension_col <- comparison_table$`Individual respondent characteristic/variable`
dim_breaks <- which(c(TRUE, dimension_col[-1] != dimension_col[-nrow(comparison_table)]))

## Table caption
caption_s1 <- as_paragraph(as_chunk(
  sprintf("Table S1. Comparison of weighted and unweighted samples including the difference between the two (in percentage points; pp) across 11 weighted respondent variables (n=%d). Weights were raked on the collapsed categories described in S1 (three age bands, three regional groups of federal states, four education levels, three-category centrality items); the table shows the full questionnaire categories. pp differences show direction and magnitude of adjustment.", nrow(dorsch_weighted)),
  props = fp_text(font.family = "Arial", font.size = 10, bold = FALSE, italic = FALSE)
))

## Create Table S1; the wording of each centrality item is set in italics
ft <- flextable(comparison_table) %>%
  font(fontname = "Arial", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  align(j = 2, align = "left", part = "all") %>%
  align(j = 3:5, align = "right", part = "all") %>%
  valign(j = 1, valign = "top", part = "body") %>%
  padding(padding.top = 0, padding.bottom = 0, part = "all") %>%
  line_spacing(space = 2, part = "all") %>%
  merge_v(j = 1) %>%
  compose(
    i = ~ grepl("Fishing centrality", `Individual respondent characteristic/variable`),
    j = "Individual respondent characteristic/variable",
    value = as_paragraph(
      as_chunk(gsub("^(.*?)\"(.*)\"$", "\\1", `Individual respondent characteristic/variable`)),
      as_i(gsub("^.*?\"(.*)\".*$", "\\1", `Individual respondent characteristic/variable`))
    )
  ) %>%
  hline(i = dim_breaks[-1] - 1, border = fp_border(color = "black", width = 1), part = "body") %>%
  set_caption(
    caption = caption_s1,
    align_with_table = FALSE,
    fp_p = fp_par(text.align = "left", line_spacing = 2, padding = 0)
  ) %>%
  autofit(add_w = 0, add_h = 0, part = "body") %>%
  width(j = 1, width = 5.6, unit = "cm") %>%
  width(j = 2, width = 5, unit = "cm") %>%
  width(j = 3:5, width = 3, unit = "cm")

## Save Table S1
save_as_docx(ft, path = file.path(path_tables, "table_s1_weighting_comparison.docx"))

## Print a summary of the weights
cat("\nSummary of the survey weights\n")
print(summary(dorsch_weighted$weights))
cat("\nCoefficient of variation:", sd(dorsch_weighted$weights, na.rm = TRUE) / mean(dorsch_weighted$weights, na.rm = TRUE), "\n")
cat("\nFinal sample size:", nrow(dorsch_weighted), "\n")
print(head(comparison_table, 30))

## Create histogram of the weights; the dashed line marks a weight of 1
weight_plot <- ggplot(dorsch_weighted, aes(x = weights)) +
  geom_histogram(bins = 30, fill = "#2C3E50", colour = "white", alpha = 0.8) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "#E74C3C", linewidth = 1) +
  labs(x = "Weight", y = "Frequency") +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10))
  )

## Save figure
ggsave(filename = file.path(path_figures, "FigS1_weighted_distribution.png"), plot = weight_plot, width = 8, height = 6, dpi = 300)
ggsave(filename = file.path(path_figures, "FigS1_weighted_distribution.pdf"), plot = weight_plot, width = 8, height = 6)
print(weight_plot)

## End of script ##
