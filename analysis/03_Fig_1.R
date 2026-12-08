## ----------------------------------------------------------------------
## Figure 1 – unweighted pairwise comparisons between the factor
## dimensions and between the actor groups
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(gridExtra)
library(grid)
library(ggtext)

## Read main data
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Keep respondents who answered the factor question (Q8)
dat_filtered <- dat %>% filter(Q8check == 1)

## Create composite scores for the three factor dimensions
dat_filtered$construct_commercial <- rowMeans(
  dat_filtered[,c("f_Q_8A3_1", "f_Q_8A1_1", "f_Q_8A4_1", "f_Q_8A18_1", "f_Q_8A19_1")],
  na.rm = FALSE
)

dat_filtered$construct_ecological <- rowMeans(
  dat_filtered[,c("f_Q_8A12_1", "f_Q_8A17_1", "f_Q_8A8_1", "f_Q_8A7_1",
                  "f_Q_8A13_1", "f_Q_8A16_1", "f_Q_8A14_1", "f_Q_8A9_1",
                  "f_Q_8A10_1", "f_Q_8A11_1")],
  na.rm = FALSE
)

dat_filtered$construct_recreational <- rowMeans(
  dat_filtered[,c("f_Q_8A6_1", "f_Q_8A2_1", "f_Q_8A5_1")],
  na.rm = FALSE
)

## Factor variables and labels for the pairwise comparisons
q8_vars <- c("construct_commercial", "construct_ecological", "construct_recreational")
q8_labels <- c(
  "Commercial fishery/fishery policies",
  "Ecological",
  "Recreational angler related"
)

## All unique pairs of factor dimensions
factor_pairs <- expand_grid(i = seq_along(q8_vars), j = seq_along(q8_vars)) %>%
  filter(i < j) %>%
  mutate(var1 = q8_vars[i], var2 = q8_vars[j],
         label1 = q8_labels[i], label2 = q8_labels[j],
         comparison = paste0(label1, " vs.\n", label2),
         category = "Factors")

## Create composite scores for the actor groups (Q9)
dat_filtered$construct_comm_fishers <- rowMeans(
  dat_filtered[,c("f_Q_9A8_1", "f_Q_9A7_1")],
  na.rm = FALSE
)

dat_filtered$construct_politicians <- rowMeans(
  dat_filtered[,c("f_Q_9A4_1", "f_Q_9A3_1", "f_Q_9A2_1", "f_Q_9A1_1")],
  na.rm = FALSE
)

dat_filtered$construct_nature_agri <- rowMeans(
  dat_filtered[,c("f_Q_9A6_1", "f_Q_9A5_1")],
  na.rm = FALSE
)

dat_filtered$construct_scientists <- rowMeans(
  dat_filtered[,c("f_Q_9A10_1", "f_Q_9A11_1")],
  na.rm = FALSE
)

dat_filtered$construct_anglers <- dat_filtered$f_Q_9A9_1

## Actor variables and labels for the pairwise comparisons
q9_vars <- c("construct_comm_fishers", "construct_politicians", "construct_nature_agri",
             "construct_scientists", "construct_anglers")
q9_labels <- c(
  "Commercial fishers and their federations",
  "Politicians/agencies",
  "Nature conservation/agricultural actors",
  "Scientists",
  "Anglers/recreational fishers and their federations<sup>†</sup>"
)

## All unique pairs of actor groups
actor_pairs <- expand_grid(i = seq_along(q9_vars), j = seq_along(q9_vars)) %>%
  filter(i < j) %>%
  mutate(var1 = q9_vars[i], var2 = q9_vars[j],
         label1 = q9_labels[i], label2 = q9_labels[j],
         comparison = paste0(label1, " vs.<br>", label2),
         category = "Actors")

## Combine all pairs
all_pairs <- bind_rows(
  factor_pairs %>% select(var1, var2, comparison, category),
  actor_pairs  %>% select(var1, var2, comparison, category)
)

## Wilcoxon signed-rank test, mean difference with 95% CI and Cohen's d
## for one pair of variables
unweighted_paired_test <- function(data, var1, var2) {
  df_paired <- data %>%
    select(all_of(c(var1, var2))) %>%
    filter(!is.na(.[[1]]) & !is.na(.[[2]])) %>%
    mutate(var1 = as.numeric(.[[1]]), var2 = as.numeric(.[[2]]), diff = var1 - var2)

  if(nrow(df_paired) > 10){
    wt <- wilcox.test(df_paired$var1, df_paired$var2, paired = TRUE, exact = FALSE)
    md  <- mean(df_paired$diff, na.rm = TRUE)
    sdv <- sd(df_paired$diff, na.rm = TRUE)
    se  <- sdv / sqrt(nrow(df_paired))
    tibble(mean_diff = md, sd_diff = sdv, se_diff = se,
           lower_ci = md - 1.96*se, upper_ci = md + 1.96*se,
           cohens_d = md / sdv, p_value = wt$p.value, n = nrow(df_paired))
  } else {
    tibble(mean_diff = NA_real_, sd_diff = NA_real_, se_diff = NA_real_,
           lower_ci = NA_real_, upper_ci = NA_real_,
           cohens_d = NA_real_, p_value = NA_real_, n = nrow(df_paired))
  }
}

## Apply the test to all pairs
results_unweighted <- map_dfr(seq_len(nrow(all_pairs)), function(idx){
  pair <- all_pairs[idx,]
  test_result <- unweighted_paired_test(dat_filtered, pair$var1, pair$var2)
  bind_cols(
    tibble(comparison = pair$comparison, category = pair$category),
    test_result
  )
})

## Adjust p-values for multiple comparisons (Benjamini–Hochberg) within
## factors and within actors
results_unweighted <- results_unweighted %>%
  group_by(category) %>%
  mutate(p_adj = p.adjust(p_value, method = "BH")) %>%
  ungroup()

## Create the two-panel figure
create_figure <- function(results_unweighted) {

  sel_factors <- filter(results_unweighted, category == "Factors") %>% arrange(p_adj)
  sel_actors  <- filter(results_unweighted, category == "Actors") %>% arrange(p_adj)

  ## Order the comparisons by mean difference and add effect size labels
  make_panel_df <- function(df){
    df %>%
      mutate(comparison_label = comparison, es_label = sprintf("d=%.2f", cohens_d)) %>%
      arrange(mean_diff) %>%
      mutate(comp = factor(comparison_label, levels = comparison_label), xpos = as.numeric(comp))
  }
  pf_dat <- make_panel_df(sel_factors)
  pa_dat <- make_panel_df(sel_actors)
  pf_lines <- pf_dat %>% distinct(xpos)
  pa_lines <- pa_dat %>% distinct(xpos)

  ## Axis limits that leave room for the effect size labels
  panel_limits <- function(d, offset = 0.26, pad_right = 0.10, pad_left = 0.08){
    ymin_dat <- min(d$lower_ci, na.rm = TRUE)
    ymax_dat <- max(d$upper_ci, na.rm = TRUE)
    span <- ymax_dat - ymin_dat
    y_lab <- ymax_dat + offset*span
    y_min_plot <- ymin_dat - pad_left*span
    y_max_plot <- y_lab + pad_right*span
    list(ymin = y_min_plot, ymax = y_max_plot, ylab = y_lab)
  }
  lims_f <- if(nrow(pf_dat)) panel_limits(pf_dat) else list(ymin=-1,ymax=1,ylab=1)
  lims_a <- if(nrow(pa_dat)) panel_limits(pa_dat) else list(ymin=-1,ymax=1,ylab=1)

  ## Use the same axis limits and label position in both panels
  shared_ylim <- c(min(lims_f$ymin, lims_a$ymin), max(lims_f$ymax, lims_a$ymax))
  shared_ylab <- max(lims_f$ylab, lims_a$ylab)
  shared_ylab_text <- shared_ylab + 0.03 * diff(shared_ylim)

  ## One panel; the comparison labels are passed in as a theme element
  ## because the actor labels use markdown (line break and superscript)
  make_panel <- function(panel_dat, panel_lines, comparison_text){
    ggplot(panel_dat, aes(x = comp, y = mean_diff)) +
      geom_segment(data = panel_lines,
                   aes(x = xpos, xend = xpos, y = shared_ylim[1], yend = 1.55),
                   linetype = "17", colour = "black", alpha = 0.9, linewidth = 1,
                   inherit.aes = FALSE) +
      geom_hline(yintercept = 0, linetype = "solid", colour = "red", alpha = 0.7) +
      geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.3, colour = "black", linewidth = 0.9) +
      geom_point(shape = 21, size = 7, stroke = 0, fill = "black") +
      geom_point(shape = 21, size = 7, stroke = 1, colour = "black", fill = NA) +
      geom_text(aes(y = shared_ylab_text, label = es_label), hjust = 1, size = 12.5, family = "Arial") +
      coord_flip(clip = "off") +
      scale_x_discrete(expand = expansion(add = 0.6)) +
      scale_y_continuous(limits = shared_ylim, expand = expansion(mult = c(0, 0))) +
      labs(x = NULL, y = "Mean difference (± 95% CI)") +
      theme_bw(base_size = 38) +
      theme(axis.text.y = comparison_text,
            axis.text.x = element_text(size = 38, family = "Arial"),
            axis.title  = element_text(size = 38, family = "Arial"),
            plot.title  = element_blank(),
            plot.caption = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            plot.margin = margin(5.5, 20, 5.5, 20))
  }

  p_factors <- make_panel(
    pf_dat, pf_lines,
    element_text(size = 38, family = "Arial", lineheight = 0.9, margin = margin(r = 0, l = 0, t = 3, b = 0))
  )
  p_actors <- make_panel(
    pa_dat, pa_lines,
    element_markdown(size = 38, family = "Arial", lineheight = 0.9, margin = margin(r = 0, l = 0, t = 3, b = 0))
  )

  ## Give both panels the same column widths
  g1 <- ggplotGrob(p_factors)
  g2 <- ggplotGrob(p_actors)
  mw <- unit.pmax(g1$widths, g2$widths)
  g1$widths <- mw
  g2$widths <- mw

  ## Panel labels
  lab_A <- textGrob(
    expression(bold("A")),
    x = unit(0, "npc") + unit(2, "mm"),
    y = unit(1, "npc") - unit(11.5, "mm"),
    just = c("left","top"),
    gp = gpar(fontsize = 46, fontfamily = "Arial")
  )

  lab_B <- textGrob(
    expression(bold(paste("B"))),
    x = unit(0, "npc") + unit(2, "mm"),
    y = unit(1, "npc") - unit(9, "mm"),
    just = c("left","top"),
    gp = gpar(fontsize = 46, fontfamily = "Arial")
  )

  g1 <- arrangeGrob(g1, top = lab_A)
  g2 <- arrangeGrob(g2, top = lab_B)

  grid.arrange(g1, g2, ncol = 1, heights = c(nrow(pf_dat) * 1.25, nrow(pa_dat)))
}

## Save figure
p_unweighted <- create_figure(results_unweighted)
ggsave(file.path(path_figures, "Fig_1.png"), p_unweighted, width = 25, height = 26, dpi = 300, bg = "white")

cat("\nFigure 1 saved to", path_figures, "\n")
cat(sprintf("Panel A shows %d pairwise comparisons between factor dimensions\n", nrow(filter(results_unweighted, category == "Factors"))))
cat(sprintf("Panel B shows %d pairwise comparisons between actor groups\n", nrow(filter(results_unweighted, category == "Actors"))))

## Print unweighted means and standard deviations of the composite scores
## for reporting in the text
cat("\nUnweighted means and standard deviations of the composite scores\n")

cat("\nFactor dimensions (Q8)\n")
for(i in seq_along(q8_vars)) {
  vals <- dat_filtered[[q8_vars[i]]]
  vals <- vals[!is.na(vals)]
  cat(sprintf("%s: M=%.2f, SD=%.2f, n=%d\n", q8_labels[i], mean(vals), sd(vals), length(vals)))
}

cat("\nActor groups (Q9)\n")
q9_labels_clean <- c("Commercial fishers and their federations", "Politicians/agencies",
                     "Nature conservation/agricultural actors", "Scientists",
                     "Anglers/recreational fishers and their federations")
for(i in seq_along(q9_vars)) {
  vals <- dat_filtered[[q9_vars[i]]]
  vals <- vals[!is.na(vals)]
  cat(sprintf("%s: M=%.2f, SD=%.2f, n=%d\n", q9_labels_clean[i], mean(vals), sd(vals), length(vals)))
}

## Print the test statistics for reporting in the text
cat("\nWilcoxon signed-rank tests\n")

cat("\nFactor dimension comparisons (panel A)\n")
results_unweighted %>%
  filter(category == "Factors") %>%
  mutate(comparison_clean = gsub("\n", " ", comparison)) %>%
  rowwise() %>%
  mutate(report_string = sprintf("%s: n=%d, p=%s, p_adj=%s, Cohen's d=%.2f",
                                 comparison_clean, n,
                                 ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
                                 ifelse(p_adj < 0.001, "<0.001", sprintf("%.3f", p_adj)),
                                 cohens_d)) %>%
  pull(report_string) %>%
  cat(sep = "\n")

cat("\n\nActor group comparisons (panel B)\n")
results_unweighted %>%
  filter(category == "Actors") %>%
  mutate(comparison_clean = gsub("<br>", " ", comparison)) %>%
  rowwise() %>%
  mutate(report_string = sprintf("%s: n=%d, p=%s, p_adj=%s, Cohen's d=%.2f",
                                 comparison_clean, n,
                                 ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
                                 ifelse(p_adj < 0.001, "<0.001", sprintf("%.3f", p_adj)),
                                 cohens_d)) %>%
  pull(report_string) %>%
  cat(sep = "\n")

## End of script ##
