## ----------------------------------------------------------------------
## Tables 1 and 2 – weighted attribution of causal responsibility to
## factors and actors, with resident versus non-resident comparisons
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(flextable)
library(officer)

## Read main data
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Keep respondents who answered the factor question (Q8) and the actor
## question (Q9), using the sample flags supplied with the data
dat_q8 <- dat %>% filter(Q8check == 1)
dat_q9 <- dat %>% filter(Q9check == 1)

## Add residency variable and weights
dat_q8 <- dat_q8 %>% mutate(resident = ifelse(bund %in% c(8, 15), 1, 0), weight = weights_Dieter_w2_alle)
dat_q9 <- dat_q9 %>% mutate(resident = ifelse(bund %in% c(8, 15), 1, 0), weight = weights_Dieter_w2_alle)

## Unweighted sample sizes for display
n_total_q8 <- nrow(dat_q8)
n_resident_q8 <- sum(dat_q8$resident == 1)
n_tourist_q8 <- sum(dat_q8$resident == 0)

n_total_q9 <- nrow(dat_q9)
n_resident_q9 <- sum(dat_q9$resident == 1)
n_tourist_q9 <- sum(dat_q9$resident == 0)

## Weighted statistics for one item or composite, following the SPSS
## approach used for the first survey wave
calc_weighted_stats_spss <- function(data, var, is_factor = FALSE) {
  data <- data %>% filter(!is.na(!!sym(var)))

  ## Weighted percentages: <3.5 vs ≥3.5 for composites, 1-3 vs 4-6 for items
  if(is_factor) {
    overall_low <- 100 * sum(data$weight[data[[var]] < 3.5]) / sum(data$weight)
    overall_high <- 100 * sum(data$weight[data[[var]] >= 3.5]) / sum(data$weight)
  } else {
    overall_low <- 100 * sum(data$weight[data[[var]] >= 1 & data[[var]] <= 3]) / sum(data$weight)
    overall_high <- 100 * sum(data$weight[data[[var]] >= 4 & data[[var]] <= 6]) / sum(data$weight)
  }

  ## Overall weighted mean and variance
  overall_mean <- weighted.mean(data[[var]], data$weight, na.rm = TRUE)
  wt_sum <- sum(data$weight)
  overall_var <- sum(data$weight * (data[[var]] - overall_mean)^2) / (wt_sum - 1)
  overall_sd <- sqrt(overall_var)

  ## Split by residency
  res_data <- data %>% filter(resident == 1)
  tour_data <- data %>% filter(resident == 0)

  ## Resident statistics
  res_mean <- weighted.mean(res_data[[var]], res_data$weight, na.rm = TRUE)
  res_wt_sum <- sum(res_data$weight)
  res_var <- sum(res_data$weight * (res_data[[var]] - res_mean)^2) / (res_wt_sum - 1)
  res_sd <- sqrt(res_var)
  res_n <- nrow(res_data)

  if(is_factor) {
    res_low <- 100 * sum(res_data$weight[res_data[[var]] < 3.5]) / sum(res_data$weight)
    res_high <- 100 * sum(res_data$weight[res_data[[var]] >= 3.5]) / sum(res_data$weight)
  } else {
    res_low <- 100 * sum(res_data$weight[res_data[[var]] >= 1 & res_data[[var]] <= 3]) / sum(res_data$weight)
    res_high <- 100 * sum(res_data$weight[res_data[[var]] >= 4 & res_data[[var]] <= 6]) / sum(res_data$weight)
  }

  ## Non-resident statistics
  tour_mean <- weighted.mean(tour_data[[var]], tour_data$weight, na.rm = TRUE)
  tour_wt_sum <- sum(tour_data$weight)
  tour_var <- sum(tour_data$weight * (tour_data[[var]] - tour_mean)^2) / (tour_wt_sum - 1)
  tour_sd <- sqrt(tour_var)
  tour_n <- nrow(tour_data)

  if(is_factor) {
    tour_low <- 100 * sum(tour_data$weight[tour_data[[var]] < 3.5]) / sum(tour_data$weight)
    tour_high <- 100 * sum(tour_data$weight[tour_data[[var]] >= 3.5]) / sum(tour_data$weight)
  } else {
    tour_low <- 100 * sum(tour_data$weight[tour_data[[var]] >= 1 & tour_data[[var]] <= 3]) / sum(tour_data$weight)
    tour_high <- 100 * sum(tour_data$weight[tour_data[[var]] >= 4 & tour_data[[var]] <= 6]) / sum(tour_data$weight)
  }

  ## Weighted t test using the actual (not effective) sample sizes
  se <- sqrt((res_var / res_n) + (tour_var / tour_n))
  t_stat <- (res_mean - tour_mean) / se

  ## Welch–Satterthwaite degrees of freedom
  df <- ((res_var/res_n) + (tour_var/tour_n))^2 / (((res_var/res_n)^2 / (res_n - 1)) + ((tour_var/tour_n)^2 / (tour_n - 1)))

  ## Two-tailed p-value
  p_value <- 2 * pt(abs(t_stat), df, lower.tail = FALSE)

  list(
    overall = list(mean = overall_mean, sd = overall_sd, low = overall_low, high = overall_high),
    resident = list(mean = res_mean, sd = res_sd, low = res_low, high = res_high, n = res_n),
    tourist = list(mean = tour_mean, sd = tour_sd, low = tour_low, high = tour_high, n = tour_n),
    t_stat = t_stat,
    df = df,
    p_value = p_value
  )
}

## ----------------------------------------------------------------------
## Table 1: factors
## ----------------------------------------------------------------------

## Create composite scores for the three factor dimensions
dat_q8 <- dat_q8 %>%
  mutate(
    commercial_factor = rowMeans(select(., f_Q_8A1_1, f_Q_8A3_1, f_Q_8A4_1, f_Q_8A18_1, f_Q_8A19_1), na.rm = TRUE),
    ecological_factor = rowMeans(select(., f_Q_8A7_1:f_Q_8A14_1, f_Q_8A16_1, f_Q_8A17_1), na.rm = TRUE),
    recreational_factor = rowMeans(select(., f_Q_8A2_1, f_Q_8A5_1, f_Q_8A6_1), na.rm = TRUE)
  )

## Calculate statistics in the order the rows appear in the table
table1_data <- list()
table1_data[["Commercial fishery / fishery policies"]] <- calc_weighted_stats_spss(dat_q8, "commercial_factor", is_factor = TRUE)
table1_data[["  Trawl nets of commercial fishery"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A3_1")
table1_data[["  Cod harvest by commercial fishery"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A1_1")
table1_data[["  Level of fishing quotas for commercial fishery"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A4_1")
table1_data[["  Fisheries policy decisions"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A18_1")
table1_data[["  Environmental policy decisions"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A19_1")
table1_data[["Ecological factors"]] <- calc_weighted_stats_spss(dat_q8, "ecological_factor", is_factor = TRUE)
table1_data[["  Oxygen content"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A12_1")
table1_data[["  Nutrient inputs"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A17_1")
table1_data[["  Spawning/growing conditions for juvenile cod"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A8_1")
table1_data[["  Baltic Sea habitat quality for cod"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A7_1")
table1_data[["  Water temperature"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A13_1")
table1_data[["  Environmental degradation"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A16_1")
table1_data[["  Climate change effects other than temperature"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A14_1")
table1_data[["  Predation pressure on cod by natural predators"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A9_1")
table1_data[["  Food availability for cod"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A10_1")
table1_data[["  Salinity"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A11_1")
table1_data[["Recreational angling"]] <- calc_weighted_stats_spss(dat_q8, "recreational_factor", is_factor = TRUE)
table1_data[["  Cod management regulations (comm. and rec.)"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A6_1")
table1_data[["  Cod harvest by recreational anglers"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A2_1")
table1_data[["  Cod harvest regulations for recreational anglers"]] <- calc_weighted_stats_spss(dat_q8, "f_Q_8A5_1")

## Range of degrees of freedom for the table note
all_dfs_t1 <- map_dbl(table1_data, "df")
all_dfs_t1 <- all_dfs_t1[is.finite(all_dfs_t1)]
df_min_t1 <- floor(min(all_dfs_t1))
df_max_t1 <- ceiling(max(all_dfs_t1))

## ----------------------------------------------------------------------
## Table 2: actors
## ----------------------------------------------------------------------

## Create composite scores for the four actor groups
dat_q9 <- dat_q9 %>%
  mutate(
    commercial_combined = rowMeans(select(., f_Q_9A7_1, f_Q_9A8_1), na.rm = TRUE),
    politicians_combined = rowMeans(select(., f_Q_9A1_1:f_Q_9A4_1), na.rm = TRUE),
    nature_agr_combined = rowMeans(select(., f_Q_9A5_1, f_Q_9A6_1), na.rm = TRUE),
    scientists_combined = rowMeans(select(., f_Q_9A10_1, f_Q_9A11_1), na.rm = TRUE)
  )

## Calculate statistics in the order the rows appear in the table
table2_data <- list()
table2_data[["Commercial fishers and their federations"]] <- calc_weighted_stats_spss(dat_q9, "commercial_combined", is_factor = TRUE)
table2_data[["  Foreign commercial fishers and their federations"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A8_1")
table2_data[["  German commercial fishers and their federations"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A7_1")
table2_data[["All groups of politicians / agencies"]] <- calc_weighted_stats_spss(dat_q9, "politicians_combined", is_factor = TRUE)
table2_data[["  Politicians/agencies at the EU level"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A4_1")
table2_data[["  Politicians/agencies at the federal government level"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A3_1")
table2_data[["  Politicians/agencies at the state government level"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A2_1")
table2_data[["  Politicians/agencies at the community level"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A1_1")
table2_data[["Nature conservation / agricultural actors"]] <- calc_weighted_stats_spss(dat_q9, "nature_agr_combined", is_factor = TRUE)
table2_data[["  Agricultural actors and their federations"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A6_1")
table2_data[["  Nature conservation actors and their federations"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A5_1")
table2_data[["Scientists"]] <- calc_weighted_stats_spss(dat_q9, "scientists_combined", is_factor = TRUE)
table2_data[["  Scientists from the Thünen Institute"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A10_1")
table2_data[["  Scientists from other research institutions"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A11_1")
table2_data[["Anglers/recreational fishers and their federations"]] <- calc_weighted_stats_spss(dat_q9, "f_Q_9A9_1")

## Range of degrees of freedom for the table note
all_dfs_t2 <- map_dbl(table2_data, "df")
all_dfs_t2 <- all_dfs_t2[is.finite(all_dfs_t2)]
df_min_t2 <- floor(min(all_dfs_t2))
df_max_t2 <- ceiling(max(all_dfs_t2))

## ----------------------------------------------------------------------
## Format the results as data frames
## ----------------------------------------------------------------------

## Format p-values, marking significant differences with an asterisk
format_p <- function(p) {
  case_when(
    p < 0.001 ~ "<0.001*",
    p < 0.05 ~ sprintf("%.3f*", p),
    TRUE ~ sprintf("%.3f", p)
  )
}

## One row per item or composite
create_table_df <- function(data) {
  map_dfr(names(data), function(name) {
    stats <- data[[name]]
    data.frame(
      Item = name,
      Total_Low = sprintf("%.1f", stats$overall$low),
      Total_High = sprintf("%.1f", stats$overall$high),
      Total_Mean = sprintf("%.2f", stats$overall$mean),
      Total_SD = sprintf("%.2f", stats$overall$sd),
      Res_Low = sprintf("%.1f", stats$resident$low),
      Res_High = sprintf("%.1f", stats$resident$high),
      Res_Mean = sprintf("%.2f", stats$resident$mean),
      Res_SD = sprintf("%.2f", stats$resident$sd),
      Tour_Low = sprintf("%.1f", stats$tourist$low),
      Tour_High = sprintf("%.1f", stats$tourist$high),
      Tour_Mean = sprintf("%.2f", stats$tourist$mean),
      Tour_SD = sprintf("%.2f", stats$tourist$sd),
      t = sprintf("%.3f", stats$t_stat),
      p = format_p(stats$p_value)
    )
  })
}

table1_df <- create_table_df(table1_data)
table2_df <- create_table_df(table2_data)

## Add a blank row between the groups of items
blank_row <- data.frame(
  Item = " ",
  Total_Low = " ", Total_High = " ", Total_Mean = " ", Total_SD = " ",
  Res_Low = " ", Res_High = " ", Res_Mean = " ", Res_SD = " ",
  Tour_Low = " ", Tour_High = " ", Tour_Mean = " ", Tour_SD = " ",
  t = " ", p = " ",
  stringsAsFactors = FALSE
)
table1_df <- rbind(table1_df[1:6,], blank_row, table1_df[7:nrow(table1_df),])
table1_df <- rbind(table1_df[1:15,], blank_row, table1_df[16:nrow(table1_df),])
table1_df <- rbind(table1_df[1:19,], blank_row, table1_df[20:nrow(table1_df),])
table2_df <- rbind(table2_df[1:3,], blank_row, table2_df[4:nrow(table2_df),])
table2_df <- rbind(table2_df[1:9,], blank_row, table2_df[10:nrow(table2_df),])
table2_df <- rbind(table2_df[1:13,], blank_row, table2_df[14:nrow(table2_df),])
table2_df <- rbind(table2_df[1:17,], blank_row, table2_df[18:nrow(table2_df),])

blank_rows_table1 <- which(table1_df$Item == " ")
blank_rows_table2 <- which(table2_df$Item == " ")

## ----------------------------------------------------------------------
## Create Word documents
## ----------------------------------------------------------------------

## Empty landscape document with narrow margins
make_landscape_doc <- function() {
  landscape <- prop_section(
    page_size = page_size(orient = "landscape"),
    page_margins = page_mar(top = 0.5, bottom = 0.5, left = 0.75, right = 0.75, header = 0.3, footer = 0.3)
  )
  read_docx() %>% body_set_default_section(landscape)
}

border_line <- fp_border(color = "black", width = 1)

## Text styles for the table legends and notes
txt <- fp_text(font.size = 10, font.family = "Arial")
txt_bold <- update(txt, bold = TRUE)
txt_italic <- update(txt, italic = TRUE)
txt_super <- update(txt, vertical.align = "superscript")
double_spaced <- fp_par(line_spacing = 2)

## Table legends
legend_t1 <- fpar(
  ftext("Table 1.", prop = txt_bold),
  ftext(" Relative weighted frequencies (%), mean scores (", prop = txt),
  ftext("M", prop = txt_italic),
  ftext("), and standard deviations (", prop = txt),
  ftext("SD", prop = txt_italic),
  ftext(") of German cod anglers' attribution of causal responsibility for the current state of the western Baltic cod stock to factors, with differences between resident and non-resident anglers (survey-weighted ", prop = txt),
  ftext("t", prop = txt_italic),
  ftext(" tests accounting for sample weights). Sample sizes (", prop = txt),
  ftext("n", prop = txt_italic),
  ftext(") shown are unweighted, reflecting the number of surveyed respondents. The six-point scale item scores equate to 1=no contribution at all, 2=very low contribution, 3=low contribution, 4=high contribution, 5=very high contribution, 6=(nearly) sole contribution. Item scores per factor were averaged and classified as <3.5 versus ≥3.5.", prop = txt),
  fp_p = double_spaced
)

legend_t2 <- fpar(
  ftext("Table 2.", prop = txt_bold),
  ftext(" Relative weighted frequencies (%), mean scores (", prop = txt),
  ftext("M", prop = txt_italic),
  ftext("), and standard deviations (", prop = txt),
  ftext("SD", prop = txt_italic),
  ftext(") of German cod anglers' attribution of causal responsibility for the current state of the western Baltic cod stock to predefined groups of actors, with differences between resident and non-resident anglers (survey-weighted ", prop = txt),
  ftext("t", prop = txt_italic),
  ftext(" tests accounting for sample weights). Sample sizes (", prop = txt),
  ftext("n", prop = txt_italic),
  ftext(") shown are unweighted, reflecting the number of surveyed respondents. The six-point scale item scores equate to 1=no contribution at all, 2=very low contribution, 3=low contribution, 4=high contribution, 5=very high contribution, 6=(nearly) sole contribution. Item scores per actor group were averaged and classified as <3.5 versus ≥3.5.", prop = txt),
  fp_p = double_spaced
)

## Table notes
footnote_t1 <- fpar(
  ftext("Note", prop = txt_italic),
  ftext(". For a definition of resident versus non-resident anglers see text. ", prop = txt),
  ftext("a", prop = txt_super),
  ftext("df", prop = txt_italic),
  ftext(sprintf(" = %.0f–%.0f. * Indicates statistical significance at ", df_min_t1, df_max_t1), prop = txt),
  ftext("p", prop = txt_italic),
  ftext("<0.05 (two-tailed test).", prop = txt),
  fp_p = double_spaced
)

footnote_t2 <- fpar(
  ftext("Note", prop = txt_italic),
  ftext(". For a definition of resident versus non-resident anglers see text. ", prop = txt),
  ftext("a", prop = txt_super),
  ftext("df", prop = txt_italic),
  ftext(sprintf(" = %.0f–%.0f. ", df_min_t2, df_max_t2), prop = txt),
  ftext("b", prop = txt_super),
  ftext(" The Federal Republic of Germany consists of 16 federal states (Bundesländer). * Indicates statistical significance at ", prop = txt),
  ftext("p", prop = txt_italic),
  ftext("<0.05 (two-tailed test).", prop = txt),
  fp_p = double_spaced
)

## Create Table 1
ft1 <- flextable(table1_df) %>%
  set_header_labels(
    Total_Low = "% 1–3", Total_High = "% 4–6", Total_Mean = "M", Total_SD = "SD",
    Res_Low = "% 1–3", Res_High = "% 4–6", Res_Mean = "M", Res_SD = "SD",
    Tour_Low = "% 1–3", Tour_High = "% 4–6", Tour_Mean = "M", Tour_SD = "SD",
    p = "p"
  ) %>%
  compose(j = "Item", part = "header", value = as_paragraph("Factor / item")) %>%
  compose(j = "t", part = "header", value = as_paragraph(as_i("t"), as_sup("a"))) %>%
  add_header_row(values = c("", "Scale score", "Scale score", "Scale score", ""), colwidths = c(1, 4, 4, 4, 2)) %>%
  merge_h(i = 2, part = "header") %>%
  add_header_row(
    values = c(
      "",
      paste0("Total (n=", n_total_q8, ")"),
      paste0("Resident anglers (n=", n_resident_q8, ")"),
      paste0("Non-resident anglers (n=", n_tourist_q8, ")"),
      ""
    ),
    colwidths = c(1, 4, 4, 4, 2)
  ) %>%
  font(fontname = "Arial", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  italic(i = 2:3, j = c(4, 5, 8, 9, 12, 13), part = "header") %>%
  italic(i = 2:3, j = 15, part = "header") %>%
  width(j = 1, width = 8.7/2.54) %>%
  width(j = c(2, 3, 6, 7, 10, 11), width = 1.4/2.54) %>%
  width(j = c(4, 5, 8, 9, 12, 13), width = 1.3/2.54) %>%
  width(j = 14:15, width = 1.7/2.54) %>%
  border_remove() %>%
  border(i = 1, j = 2:15, border.bottom = border_line, part = "header") %>%
  border(i = 2, border.top = border_line, border.bottom = border_line, part = "header") %>%
  border(i = 3, border.bottom = border_line, part = "header") %>%
  border(i = nrow(table1_df), border.bottom = border_line, part = "body") %>%
  padding(padding.top = 0.5, padding.bottom = 0.5, part = "all") %>%
  line_spacing(space = 1, part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  align(i = 1, j = 2:15, align = "left", part = "header") %>%
  align(i = 2, j = 2:15, align = "left", part = "header") %>%
  align(j = 2:15, align = "center", i = 3, part = "header") %>%
  align(j = 2:15, align = "center", part = "body")

## Shrink the blank rows between groups
for(i in blank_rows_table1) {
  ft1 <- ft1 %>%
    height(i = i, height = 0.2, part = "body") %>%
    fontsize(i = i, size = 4, part = "body") %>%
    color(i = i, color = "white", part = "body")
}

## Create Table 2
ft2 <- flextable(table2_df) %>%
  compose(j = "Item", part = "header", value = as_paragraph("(Combined) actor group")) %>%
  compose(j = "t", part = "header", value = as_paragraph(as_i("t"), as_sup("a"))) %>%
  compose(j = "Total_Low", part = "header", value = as_paragraph("% 1–3")) %>%
  compose(j = "Total_High", part = "header", value = as_paragraph("% 4–6")) %>%
  compose(j = "Total_Mean", part = "header", value = as_paragraph(as_i("M"))) %>%
  compose(j = "Total_SD", part = "header", value = as_paragraph("SD")) %>%
  compose(j = "Res_Low", part = "header", value = as_paragraph("% 1–3")) %>%
  compose(j = "Res_High", part = "header", value = as_paragraph("% 4–6")) %>%
  compose(j = "Res_Mean", part = "header", value = as_paragraph(as_i("M"))) %>%
  compose(j = "Res_SD", part = "header", value = as_paragraph("SD")) %>%
  compose(j = "Tour_Low", part = "header", value = as_paragraph("% 1–3")) %>%
  compose(j = "Tour_High", part = "header", value = as_paragraph("% 4–6")) %>%
  compose(j = "Tour_Mean", part = "header", value = as_paragraph(as_i("M"))) %>%
  compose(j = "Tour_SD", part = "header", value = as_paragraph("SD")) %>%
  compose(j = "p", part = "header", value = as_paragraph("p")) %>%
  add_header_row(values = c("", "Scale score", "Scale score", "Scale score", ""), colwidths = c(1, 4, 4, 4, 2)) %>%
  merge_h(i = 2, part = "header") %>%
  add_header_row(
    values = c(
      "",
      paste0("Total (n=", n_total_q9, ")"),
      paste0("Resident anglers (n=", n_resident_q9, ")"),
      paste0("Non-resident anglers (n=", n_tourist_q9, ")"),
      ""
    ),
    colwidths = c(1, 4, 4, 4, 2)
  ) %>%
  font(fontname = "Arial", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  italic(i = 3, j = 15, part = "header") %>%
  width(j = 1, width = 8.7/2.54) %>%
  width(j = c(2, 3, 6, 7, 10, 11), width = 1.4/2.54) %>%
  width(j = c(4, 5, 8, 9, 12, 13), width = 1.3/2.54) %>%
  width(j = 14:15, width = 1.7/2.54) %>%
  border_remove() %>%
  border(i = 1, j = 2:15, border.bottom = border_line, part = "header") %>%
  border(i = 2, border.top = border_line, border.bottom = border_line, part = "header") %>%
  border(i = 3, border.bottom = border_line, part = "header") %>%
  border(i = nrow(table2_df), border.bottom = border_line, part = "body") %>%
  padding(padding.top = 0.5, padding.bottom = 0.5, part = "all") %>%
  line_spacing(space = 1, part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  align(i = 1, j = 2:15, align = "left", part = "header") %>%
  align(i = 2, j = 2:15, align = "left", part = "header") %>%
  align(j = 2:15, align = "center", i = 3, part = "header") %>%
  align(j = 2:15, align = "center", part = "body")

## Shrink the blank rows between groups
for(i in blank_rows_table2) {
  ft2 <- ft2 %>%
    height(i = i, height = 0.2, part = "body") %>%
    fontsize(i = i, size = 4, part = "body") %>%
    color(i = i, color = "white", part = "body")
}

## Save Table 1
doc1 <- make_landscape_doc() %>%
  body_add_fpar(legend_t1) %>%
  body_add_flextable(ft1) %>%
  body_add_par(" ", style = "Normal") %>%
  body_add_fpar(footnote_t1)
print(doc1, target = file.path(path_tables, "table_1_residency_split_weighted.docx"))

## Save Table 2
doc2 <- make_landscape_doc() %>%
  body_add_fpar(legend_t2) %>%
  body_add_flextable(ft2) %>%
  body_add_par(" ", style = "Normal") %>%
  body_add_fpar(footnote_t2)
print(doc2, target = file.path(path_tables, "table_2_residency_split_weighted.docx"))

cat("Tables 1 and 2 saved to", path_tables, "\n")

## End of script ##
