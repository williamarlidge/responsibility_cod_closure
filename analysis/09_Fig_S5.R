## ----------------------------------------------------------------------
## Figure S5 – unweighted pairwise comparisons between the factor
## dimensions and between the actor groups, by residency (for reference
## only; not in the paper)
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

## Keep respondents who answered the factor question (Q8) and add the
## residency variable
dat_filtered <- dat %>%
  filter(Q8check == 1) %>%
  mutate(resident = ifelse(bund %in% c(8, 15), 1, 0))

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

## Split data by residency
dat_residents <- dat_filtered %>% filter(resident == 1)
dat_nonresidents <- dat_filtered %>% filter(resident == 0)

cat(sprintf("\nResidents: n=%d\n", nrow(dat_residents)))
cat(sprintf("Non-residents: n=%d\n", nrow(dat_nonresidents)))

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

## Apply the test to all pairs within one residency group and adjust the
## p-values for multiple comparisons (Benjamini–Hochberg) within factors
## and within actors
run_pairwise_tests <- function(data, all_pairs, group_label) {
  results <- map_dfr(seq_len(nrow(all_pairs)), function(idx){
    pair <- all_pairs[idx,]
    test_result <- unweighted_paired_test(data, pair$var1, pair$var2)
    bind_cols(
      tibble(comparison = pair$comparison, category = pair$category, group = group_label),
      test_result
    )
  })
  results %>%
    group_by(category) %>%
    mutate(p_adj = p.adjust(p_value, method = "BH")) %>%
    ungroup()
}

results_residents <- run_pairwise_tests(dat_residents, all_pairs, "Residents")
results_nonresidents <- run_pairwise_tests(dat_nonresidents, all_pairs, "Non-residents")

## Combine results
results_all <- bind_rows(results_residents, results_nonresidents)

## Create the two-panel figure, laid out as Figure 1
create_figure <- function(results_all) {

  ## Order the comparisons by the average mean difference and offset the
  ## two residency groups around each comparison
  make_panel_df <- function(df){
    df %>%
      mutate(comparison_label = comparison, es_label = sprintf("d=%.2f", cohens_d)) %>%
      group_by(comparison) %>%
      mutate(mean_diff_avg = mean(mean_diff)) %>%
      ungroup() %>%
      arrange(mean_diff_avg) %>%
      mutate(comp = factor(comparison_label, levels = unique(comparison_label)),
             xpos = as.numeric(comp),
             xpos_dodge = ifelse(group == "Residents", xpos - 0.15, xpos + 0.15),
             xpos_label = ifelse(group == "Residents", xpos - 0.20, xpos + 0.20))
  }

  factors_dat <- results_all %>% filter(category == "Factors") %>% make_panel_df()
  actors_dat <- results_all %>% filter(category == "Actors") %>% make_panel_df()

  ## Use the same axis limits and label position in both panels
  all_lower <- c(factors_dat$lower_ci, actors_dat$lower_ci)
  all_upper <- c(factors_dat$upper_ci, actors_dat$upper_ci)
  ymin_dat <- min(all_lower, na.rm = TRUE)
  ymax_dat <- max(all_upper, na.rm = TRUE)
  span <- ymax_dat - ymin_dat
  shared_ylab <- ymax_dat + 0.25*span
  shared_ylim <- c(ymin_dat - 0.08*span, ymax_dat + 0.30*span)

  ## Colours for residents (red) and non-residents (navy blue)
  group_colours <- c("Residents" = "#CC0000", "Non-residents" = "#000080")

  ## One panel; the actor labels use markdown (line break and superscript)
  make_plot <- function(df, use_markdown = FALSE) {
    p <- ggplot(df, aes(x = xpos_dodge, y = mean_diff, colour = group)) +
      geom_vline(data = df %>% distinct(comp, xpos), aes(xintercept = xpos),
                 linetype = "17", colour = "black", alpha = 0.9, linewidth = 1) +
      geom_hline(yintercept = 0, linetype = "solid", colour = "red", alpha = 0.7) +
      geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.3, linewidth = 0.9) +
      geom_point(shape = 21, size = 7, stroke = 0, aes(fill = group)) +
      geom_point(shape = 21, size = 7, stroke = 1, fill = NA) +
      geom_text(aes(x = xpos_label, y = shared_ylab, label = es_label),
                hjust = 1, size = 12.5, family = "Arial", show.legend = FALSE) +
      coord_flip(clip = "off") +
      scale_x_continuous(breaks = unique(df$xpos), labels = unique(df$comp), expand = expansion(add = 0.6)) +
      scale_y_continuous(limits = shared_ylim, expand = expansion(mult = c(0, 0))) +
      scale_colour_manual(values = group_colours, name = NULL) +
      scale_fill_manual(values = group_colours, name = NULL) +
      labs(x = NULL, y = "Mean difference (± 95% CI)") +
      theme_bw(base_size = 38) +
      theme(axis.text.x = element_text(size = 38, family = "Arial"),
            axis.title = element_text(size = 38, family = "Arial"),
            plot.title = element_blank(),
            plot.caption = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            plot.margin = margin(5.5, 20, 5.5, 20),
            legend.position = "none")

    if(use_markdown) {
      p <- p + theme(axis.text.y = element_markdown(size = 38, family = "Arial", lineheight = 0.9, margin = margin(r = 0, l = 0, t = 3, b = 0)))
    } else {
      p <- p + theme(axis.text.y = element_text(size = 38, family = "Arial", lineheight = 0.9, margin = margin(r = 0, l = 0, t = 3, b = 0)))
    }
    p
  }

  p_factors <- make_plot(factors_dat, use_markdown = FALSE)
  p_actors <- make_plot(actors_dat, use_markdown = TRUE)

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
    y = unit(1, "npc") - unit(13.5, "mm"),
    just = c("left","top"),
    gp = gpar(fontsize = 46, fontfamily = "Arial")
  )

  lab_B <- textGrob(
    expression(bold(paste("B"))),
    x = unit(0, "npc") + unit(2, "mm"),
    y = unit(1, "npc") - unit(11, "mm"),
    just = c("left","top"),
    gp = gpar(fontsize = 46, fontfamily = "Arial")
  )

  g1 <- arrangeGrob(g1, top = lab_A)
  g2 <- arrangeGrob(g2, top = lab_B)

  ## Horizontal legend above the panels
  legend_text <- gpar(fontsize = 38, fontfamily = "Arial")
  legend_grob <- grobTree(
    circleGrob(x = unit(0.60, "npc"), y = unit(0.5, "npc"), r = unit(10, "pt"),
               gp = gpar(fill = "#CC0000", col = "#CC0000")),
    textGrob("Residents", x = unit(0.60, "npc") + unit(18, "pt"), y = unit(0.5, "npc"),
             just = "left", gp = legend_text),
    circleGrob(x = unit(0.78, "npc"), y = unit(0.5, "npc"), r = unit(10, "pt"),
               gp = gpar(fill = "#000080", col = "#000080")),
    textGrob("Non-residents", x = unit(0.78, "npc") + unit(18, "pt"), y = unit(0.5, "npc"),
             just = "left", gp = legend_text)
  )

  grid.arrange(
    legend_grob,
    g1,
    g2,
    ncol = 1,
    heights = c(0.6, nrow(factors_dat)/2 * 1.25, nrow(actors_dat)/2)
  )
}

## Save figure
p_residency <- create_figure(results_all)
ggsave(file.path(path_figures, "Fig_S5.png"), p_residency, width = 25, height = 26, dpi = 300)

cat("\nFigure S5 saved to", path_figures, "\n")

## Print the test statistics for one residency group and one panel
print_tests <- function(group_label, category_label, line_break) {
  results_all %>%
    filter(category == category_label, group == group_label) %>%
    mutate(comparison_clean = gsub(line_break, " ", comparison)) %>%
    rowwise() %>%
    mutate(report_string = sprintf("%s: n=%d, p=%s, p_adj=%s, Cohen's d=%.2f",
                                   comparison_clean, n,
                                   ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
                                   ifelse(p_adj < 0.001, "<0.001", sprintf("%.3f", p_adj)),
                                   cohens_d)) %>%
    pull(report_string) %>%
    cat(sep = "\n")
}

cat("\nWilcoxon signed-rank tests by residency\n")

cat("\nResidents: factor dimension comparisons (panel A)\n")
print_tests("Residents", "Factors", "\n")

cat("\n\nNon-residents: factor dimension comparisons (panel A)\n")
print_tests("Non-residents", "Factors", "\n")

cat("\n\nResidents: actor group comparisons (panel B)\n")
print_tests("Residents", "Actors", "<br>")

cat("\n\nNon-residents: actor group comparisons (panel B)\n")
print_tests("Non-residents", "Actors", "<br>")

## End of script ##
