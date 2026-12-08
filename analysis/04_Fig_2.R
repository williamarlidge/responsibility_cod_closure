## ----------------------------------------------------------------------
## Figure 2 – heatmap of Spearman correlations between the factor and
## actor ratings
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(patchwork)

## Read main data
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Factor items by dimension, in the order shown in the heatmap
factor_groups <- list(
  "Commercial fishery/fishery policies" = c(
    "Trawl nets of commercial fishery",
    "Cod harvest by commercial fishery",
    "Level of fishing quotas for commercial fishery",
    "Fisheries policy decisions",
    "Environmental policy decisions"
  ),
  "Ecological" = c(
    "Spawning/growing conditions for juvenile cod",
    "Oxygen content",
    "Nutrient inputs",
    "Environmental degradation",
    "Baltic Sea habitat quality for cod",
    "Water temperature",
    "Climate change effects other than temperature",
    "Predation pressure on cod by natural predators",
    "Food availability for cod",
    "Salinity"
  ),
  "Recreational angler\nrelated" = c(
    "Cod management regulations (comm. and rec.)",
    "Cod harvest by recreational anglers",
    "Cod harvest regulations for recreational anglers"
  )
)

## Actors by actor group, in the order shown in the heatmap
actor_groups <- list(
  "Commercial fishers and their federations" = c(
    "Foreign commercial fishers and their federations",
    "German commercial fishers and their federations"
  ),
  "Politicians/agencies" = c(
    "Politicians/agencies at the EU level",
    "Politicians/agencies at the federal government level",
    "Politicians/agencies at the state government level",
    "Politicians/agencies at the local community level"
  ),
  "Nature conservation/agricultural actors" = c(
    "Agricultural actors and their federations",
    "Nature conservation actors and their federations"
  ),
  "Scientists" = c(
    "Scientists from the Thuenen Institute",
    "Scientists from other research institutions"
  ),
  "Anglers/recreational fishers and their federations" = c(
    "Anglers/recreational fishers and their federations"
  )
)

## Display orders
cause_order_en <- unlist(factor_groups, use.names = FALSE)
actor_order_en <- unlist(actor_groups, use.names = FALSE)

## Look-up of the group that each factor item and each actor belongs to
factor_group_of <- enframe(factor_groups, name = "group", value = "item") %>%
  unnest(item) %>%
  select(item, group) %>%
  deframe()

actor_group_of <- enframe(actor_groups, name = "group", value = "item") %>%
  unnest(item) %>%
  select(item, group) %>%
  deframe()

## Colours for the factor dimensions (orange, green, blue)
factor_group_colours <- c(
  "Commercial fishery/fishery policies" = "#CC7000",
  "Ecological" = "#1A6B1A",
  "Recreational angler\nrelated" = "#36628D"
)

## Colours for the actor groups (tan, teal, purple, grey, brown)
actor_group_colours <- c(
  "Commercial fishers and their federations" = "#A46A32",
  "Politicians/agencies" = "#4C7E80",
  "Nature conservation/agricultural actors" = "#7559AF",
  "Scientists" = "#4D4D4D",
  "Anglers/recreational fishers and their federations" = "#6F370F"
)

## Keep respondents who answered the factor question (Q8), as in SPSS
dat_filtered <- dat %>% filter(Q8check == 1)
cat(sprintf("\nRespondents who answered the factor question: %d\n\n", nrow(dat_filtered)))

## Factor items (Q8) and their English labels, in questionnaire order
q8_items <- c(
  f_Q_8A1_1  = "Cod harvest by commercial fishery",
  f_Q_8A2_1  = "Cod harvest by recreational anglers",
  f_Q_8A3_1  = "Trawl nets of commercial fishery",
  f_Q_8A4_1  = "Level of fishing quotas for commercial fishery",
  f_Q_8A5_1  = "Cod harvest regulations for recreational anglers",
  f_Q_8A6_1  = "Cod management regulations (comm. and rec.)",
  f_Q_8A7_1  = "Baltic Sea habitat quality for cod",
  f_Q_8A8_1  = "Spawning/growing conditions for juvenile cod",
  f_Q_8A9_1  = "Predation pressure on cod by natural predators",
  f_Q_8A10_1 = "Food availability for cod",
  f_Q_8A11_1 = "Salinity",
  f_Q_8A12_1 = "Oxygen content",
  f_Q_8A13_1 = "Water temperature",
  f_Q_8A14_1 = "Climate change effects other than temperature",
  f_Q_8A16_1 = "Environmental degradation",
  f_Q_8A17_1 = "Nutrient inputs",
  f_Q_8A18_1 = "Fisheries policy decisions",
  f_Q_8A19_1 = "Environmental policy decisions"
)

## Actors (Q9) and their English labels, in questionnaire order
q9_items <- c(
  f_Q_9A1_1  = "Politicians/agencies at the local community level",
  f_Q_9A2_1  = "Politicians/agencies at the state government level",
  f_Q_9A3_1  = "Politicians/agencies at the federal government level",
  f_Q_9A4_1  = "Politicians/agencies at the EU level",
  f_Q_9A5_1  = "Nature conservation actors and their federations",
  f_Q_9A6_1  = "Agricultural actors and their federations",
  f_Q_9A7_1  = "German commercial fishers and their federations",
  f_Q_9A8_1  = "Foreign commercial fishers and their federations",
  f_Q_9A9_1  = "Anglers/recreational fishers and their federations",
  f_Q_9A10_1 = "Scientists from the Thuenen Institute",
  f_Q_9A11_1 = "Scientists from other research institutions"
)

## Spearman correlation between each factor item and each actor, using
## the original six-point ratings and pairwise deletion of missing values
correlation_results <- map_dfr(names(q8_items), function(factor_var) {

  factor_ratings <- as.numeric(dat_filtered[[factor_var]])

  actor_tests <- map_dfr(names(q9_items), function(actor_var) {

    actor_ratings <- as.numeric(dat_filtered[[actor_var]])

    df_test <- data.frame(
      factor_rating = factor_ratings,
      actor_rating = actor_ratings
    ) %>%
      filter(!is.na(factor_rating) & !is.na(actor_rating))

    if(nrow(df_test) > 1) {
      cor_test <- cor.test(df_test$factor_rating, df_test$actor_rating,
                           method = "spearman", exact = FALSE)

      tibble(
        actor = q9_items[[actor_var]],
        rho = cor_test$estimate,
        p_val = cor_test$p.value,
        n = nrow(df_test)
      )
    } else {
      tibble(
        actor = q9_items[[actor_var]],
        rho = NA_real_,
        p_val = NA_real_,
        n = 0
      )
    }
  })

  ## Adjust p-values for multiple comparisons (Benjamini–Hochberg) within
  ## each factor item
  actor_tests$p_adj <- p.adjust(actor_tests$p_val, method = "BH")
  actor_tests$factor <- q8_items[[factor_var]]
  actor_tests
})

## Prepare data for the heatmap. Factors are reversed so that the first
## one is at the top of the y-axis. Labels combine the correlation and
## asterisks for the adjusted p-value; non-significant values are grey
plot_data <- correlation_results %>%
  mutate(
    factor = factor(factor, levels = rev(cause_order_en)),
    actor = factor(actor, levels = actor_order_en),
    factor_group = factor_group_of[as.character(factor)],
    actor_group = actor_group_of[as.character(actor)],
    sig_symbol = case_when(
      p_adj < 0.001 ~ "***",
      p_adj < 0.01 ~ "**",
      p_adj < 0.05 ~ "*",
      TRUE ~ ""
    ),
    label = ifelse(is.na(rho), "", paste0(sprintf("%.2f", rho), sig_symbol)),
    text_colour = ifelse(is.na(p_adj), "grey40", ifelse(p_adj < 0.05, "black", "grey40"))
  )

## Symmetric limits for the colour scale, rounded up to the nearest 0.1
max_abs_rho <- max(abs(plot_data$rho), na.rm = TRUE)
lim <- ceiling(max_abs_rho * 10) / 10

base_sz <- 30

## Colour the axis labels by factor dimension and actor group
factor_colours <- unname(factor_group_colours[factor_group_of[rev(cause_order_en)]])
actor_colours <- unname(actor_group_colours[actor_group_of[actor_order_en]])

## Create the heatmap. Horizontal lines separate the three factor
## dimensions and vertical lines separate the five actor groups
p_corr <- ggplot(plot_data, aes(x = actor, y = factor, fill = rho)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  geom_text(aes(label = label, colour = text_colour), size = 6.5) +
  geom_segment(aes(x = 0.5, xend = 11.5, y = 3.5, yend = 3.5), colour = "black", linewidth = 1) +
  geom_segment(aes(x = 0.5, xend = 11.5, y = 13.5, yend = 13.5), colour = "black", linewidth = 1) +
  geom_segment(aes(x = 2.5, xend = 2.5, y = 0.5, yend = 18.5), colour = "black", linewidth = 1) +
  geom_segment(aes(x = 6.5, xend = 6.5, y = 0.5, yend = 18.5), colour = "black", linewidth = 1) +
  geom_segment(aes(x = 8.5, xend = 8.5, y = 0.5, yend = 18.5), colour = "black", linewidth = 1) +
  geom_segment(aes(x = 10.5, xend = 10.5, y = 0.5, yend = 18.5), colour = "black", linewidth = 1) +
  scale_colour_identity() +
  scale_fill_gradient2(
    name = "Spearman ρ",
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-lim, lim),
    na.value = "grey70"
  ) +
  guides(fill = guide_colorbar(
    direction = "horizontal",
    title.position = "left",
    title.hjust = 0.5,
    label.position = "bottom",
    barwidth = grid::unit(10, "cm"),
    barheight = grid::unit(0.5, "cm")
  )) +
  scale_x_discrete(position = "bottom") +
  scale_y_discrete(position = "left") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = base_sz) +
  theme(
    plot.margin = margin(0, 1.2, 0.9, 1.8, "cm"),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 26, colour = actor_colours),
    axis.text.y = element_text(size = 26, colour = factor_colours),
    panel.grid = element_blank(),
    legend.position = "top",
    legend.title = element_text(size = 26, vjust = 0.9),
    legend.text = element_text(size = 26),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

## Data for the two colour legends
factor_legend_df <- data.frame(
  group = names(factor_group_colours),
  colour = factor_group_colours,
  stringsAsFactors = FALSE
)

actor_legend_df <- data.frame(
  group = names(actor_group_colours),
  colour = actor_group_colours,
  stringsAsFactors = FALSE
)

## Create the legend for the factor dimensions
p_factor_legend <- ggplot(factor_legend_df, aes(x = -0.3, y = rev(seq_along(group)) - 0.1, fill = colour)) +
  geom_tile(width = 0.8, height = 0.5) +
  geom_text(aes(x = 0.5, y = rev(seq_along(group)) - 0.1, label = gsub("/", "/\n", group)),
            hjust = 0, size = 8, lineheight = 0.9) +
  scale_fill_identity() +
  xlim(-0.8, 5) +
  ylim(0.5, 3.5) +
  labs(title = "Factor groupings") +
  theme_void() +
  theme(
    plot.title = element_text(size = 22, face = "bold", hjust = 0, vjust = -30, lineheight = 0.1,
                              margin = margin(t = 15, r = 0, b = 10, l = 0)),
    plot.margin = margin(t = 0, r = 50, b = 20, l = 0)
  )

## Create the legend for the actor groups
p_actor_legend <- ggplot(actor_legend_df, aes(x = -0.3, y = rev(seq_along(group)) - 0.1, fill = colour)) +
  geom_tile(width = 0.8, height = 0.5) +
  geom_text(aes(x = 0.5, y = rev(seq_along(group)) - 0.1,
                label = gsub("/", "/\n", gsub(" and ", " and\n", group))),
            hjust = 0, size = 8, lineheight = 0.9) +
  scale_fill_identity() +
  xlim(-0.8, 5) +
  ylim(0.5, 5.2) +
  labs(title = "Actor groupings/Actors") +
  theme_void() +
  theme(
    plot.title = element_text(size = 22, face = "bold", hjust = 0, vjust = -2, lineheight = 0.1,
                              margin = margin(t = 15, r = 0, b = 10, l = 0)),
    plot.margin = margin(t = 0, r = 50, b = 20, l = 0)
  )

## Combine the heatmap with the two legends
p_combined <- p_corr +
  (p_factor_legend / p_actor_legend + plot_layout(heights = c(1, 1.7))) +
  plot_layout(widths = c(3, 1.2))

print(p_combined)

## Save figure
ggsave(file.path(path_figures, "Fig_2.png"), p_combined, width = 28, height = 20, dpi = 300)
ggsave(file.path(path_figures, "Fig_2.pdf"), p_combined, width = 28, height = 20, device = cairo_pdf)

## Number of correlations and number significant after adjustment
n_sig <- sum(plot_data$p_adj < 0.05, na.rm = TRUE)
n_total <- sum(!is.na(plot_data$p_adj))

cat("\nFigure 2 saved to", path_figures, "\n")
cat(sprintf("Total correlations: %d\n", n_total))
cat(sprintf("Significant correlations (p < 0.05 after adjustment): %d\n", n_sig))
cat("Significance levels: * p<0.05, ** p<0.01, *** p<0.001 (adjusted within factors)\n\n")

## Check four correlations against the values in the SPSS output
check_cor <- function(factor_name, actor_name) {
  result <- correlation_results %>%
    filter(factor == factor_name, actor == actor_name) %>%
    pull(rho)
  if(length(result) > 0) sprintf("%.3f", result) else "NA"
}

cat("Checks against the SPSS output\n")
cat(sprintf("Cod harvest by commercial × Politicians local community: %s (SPSS: .129**)\n",
            check_cor("Cod harvest by commercial fishery", "Politicians/agencies at the local community level")))
cat(sprintf("Cod harvest by commercial × German commercial fishers: %s (SPSS: .391***)\n",
            check_cor("Cod harvest by commercial fishery", "German commercial fishers and their federations")))
cat(sprintf("Cod harvest by recreational × Anglers: %s (SPSS: .466***)\n",
            check_cor("Cod harvest by recreational anglers", "Anglers/recreational fishers and their federations")))
cat(sprintf("Fisheries policy × Politicians EU: %s (SPSS: .481***)\n",
            check_cor("Fisheries policy decisions", "Politicians/agencies at the EU level")))

## Print the correlations reported in Section 3.5 of the paper
cat("\nCorrelations reported in Section 3.5\n")

## Format p-values
format_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))

## Correlation, sample size and adjusted p-value for one factor–actor pair
get_full_stats <- function(factor_name, actor_name) {
  result <- correlation_results %>% filter(factor == factor_name, actor == actor_name)
  if(nrow(result) > 0) {
    sprintf("ρ=%.2f, n=%d, p_adj%s", result$rho, result$n, format_p(result$p_adj))
  } else {
    "not found"
  }
}

cat("\nFisheries policy × politicians\n")
cat(sprintf("Fisheries policy × Politicians EU: %s\n", get_full_stats("Fisheries policy decisions", "Politicians/agencies at the EU level")))
cat(sprintf("Fisheries policy × Politicians federal: %s\n", get_full_stats("Fisheries policy decisions", "Politicians/agencies at the federal government level")))
cat(sprintf("Fisheries policy × Politicians state: %s\n", get_full_stats("Fisheries policy decisions", "Politicians/agencies at the state government level")))

cat("\nRecreational harvest × anglers/recreational fishers\n")
cat(sprintf("Cod harvest by recreational × Anglers: %s\n", get_full_stats("Cod harvest by recreational anglers", "Anglers/recreational fishers and their federations")))

cat("\nCommercial fishing factors × German commercial fishers\n")
cat(sprintf("Trawl nets × German commercial fishers: %s\n", get_full_stats("Trawl nets of commercial fishery", "German commercial fishers and their federations")))
cat(sprintf("Cod harvest by commercial × German commercial fishers: %s\n", get_full_stats("Cod harvest by commercial fishery", "German commercial fishers and their federations")))
cat(sprintf("Fishing quotas × German commercial fishers: %s\n", get_full_stats("Level of fishing quotas for commercial fishery", "German commercial fishers and their federations")))
cat(sprintf("Fisheries policy × German commercial fishers: %s\n", get_full_stats("Fisheries policy decisions", "German commercial fishers and their federations")))

cat("\nCommercial fishing factors × foreign commercial fishers\n")
cat(sprintf("Trawl nets × Foreign commercial fishers: %s\n", get_full_stats("Trawl nets of commercial fishery", "Foreign commercial fishers and their federations")))
cat(sprintf("Cod harvest by commercial × Foreign commercial fishers: %s\n", get_full_stats("Cod harvest by commercial fishery", "Foreign commercial fishers and their federations")))
cat(sprintf("Fishing quotas × Foreign commercial fishers: %s\n", get_full_stats("Level of fishing quotas for commercial fishery", "Foreign commercial fishers and their federations")))
cat(sprintf("Fisheries policy × Foreign commercial fishers: %s\n", get_full_stats("Fisheries policy decisions", "Foreign commercial fishers and their federations")))

cat("\nNutrient inputs and environmental degradation × agricultural actors\n")
cat(sprintf("Nutrient inputs × Agricultural actors: %s\n", get_full_stats("Nutrient inputs", "Agricultural actors and their federations")))
cat(sprintf("Environmental degradation × Agricultural actors: %s\n", get_full_stats("Environmental degradation", "Agricultural actors and their federations")))

cat("\nSample size range\n")
cat(sprintf("n range across all 198 correlations: %d to %d\n", min(correlation_results$n), max(correlation_results$n)))
cat(sprintf("Median n: %d\n", median(correlation_results$n)))

## End of script ##
