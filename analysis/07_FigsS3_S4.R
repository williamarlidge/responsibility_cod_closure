## ----------------------------------------------------------------------
## Figures S3 and S4 – weighted mean attribution to factors and actors
## for resident anglers, non-resident anglers and all anglers (the 'All
## anglers' series was added at the R2 revision, Oct 2026, in response to
## Reviewer 3)
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(ggtext)

## Read main data
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Keep respondents who answered the factor question (Q8) and the actor
## question (Q9)
dat_q8 <- dat %>% filter(Q8check == 1)
dat_q9 <- dat %>% filter(Q9check == 1)

## Add residency variable and weights
dat_q8 <- dat_q8 %>% mutate(resident = ifelse(bund %in% c(8, 15), 1, 0), weight = weights_Dieter_w2_alle)
dat_q9 <- dat_q9 %>% mutate(resident = ifelse(bund %in% c(8, 15), 1, 0), weight = weights_Dieter_w2_alle)

## Weighted mean and standard deviation of one item for all anglers, for
## residents and for non-residents, with the weighted t test between the
## two residency groups (as in Tables 1 and 2)
calc_weighted_stats_spss <- function(data, var) {
  data <- data %>% filter(!is.na(!!sym(var)))

  ## All anglers
  overall_mean <- weighted.mean(data[[var]], data$weight, na.rm = TRUE)
  wt_sum <- sum(data$weight)
  overall_var <- sum(data$weight * (data[[var]] - overall_mean)^2) / (wt_sum - 1)
  overall_sd <- sqrt(overall_var)

  ## Split by residency
  res_data <- data %>% filter(resident == 1)
  tour_data <- data %>% filter(resident == 0)

  ## Residents
  res_mean <- weighted.mean(res_data[[var]], res_data$weight, na.rm = TRUE)
  res_wt_sum <- sum(res_data$weight)
  res_var <- sum(res_data$weight * (res_data[[var]] - res_mean)^2) / (res_wt_sum - 1)
  res_sd <- sqrt(res_var)
  res_n <- nrow(res_data)

  ## Non-residents
  tour_mean <- weighted.mean(tour_data[[var]], tour_data$weight, na.rm = TRUE)
  tour_wt_sum <- sum(tour_data$weight)
  tour_var <- sum(tour_data$weight * (tour_data[[var]] - tour_mean)^2) / (tour_wt_sum - 1)
  tour_sd <- sqrt(tour_var)
  tour_n <- nrow(tour_data)

  ## Weighted t test with Welch–Satterthwaite degrees of freedom
  se <- sqrt((res_var / res_n) + (tour_var / tour_n))
  t_stat <- (res_mean - tour_mean) / se
  df <- ((res_var/res_n) + (tour_var/tour_n))^2 / (((res_var/res_n)^2 / (res_n - 1)) + ((tour_var/tour_n)^2 / (tour_n - 1)))
  p_value <- 2 * pt(abs(t_stat), df, lower.tail = FALSE)

  list(
    resident = list(mean = res_mean, sd = res_sd, n = res_n),
    tourist = list(mean = tour_mean, sd = tour_sd, n = tour_n),
    overall = list(mean = overall_mean, sd = overall_sd, n = nrow(data)),
    p_value = p_value
  )
}

## Means, standard errors and significance markers for a set of items
prepare_plot_data <- function(data, items) {
  map_dfr(names(items), function(var) {
    stats <- calc_weighted_stats_spss(data, var)
    data.frame(
      Item = items[[var]],
      Resident_Mean = stats$resident$mean,
      Resident_SE = stats$resident$sd / sqrt(stats$resident$n),
      Tourist_Mean = stats$tourist$mean,
      Tourist_SE = stats$tourist$sd / sqrt(stats$tourist$n),
      Total_Mean = stats$overall$mean,
      Total_SE = stats$overall$sd / sqrt(stats$overall$n),
      p_value = stats$p_value,
      significant = stats$p_value < 0.05,
      sig_marker = case_when(
        stats$p_value < 0.001 ~ "***",
        stats$p_value < 0.01 ~ "**",
        stats$p_value < 0.05 ~ "*",
        TRUE ~ ""
      )
    )
  })
}

## Factor items by dimension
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
  "Recreational angler related" = c(
    "Cod management regulations (comm. and rec.)",
    "Cod harvest by recreational anglers",
    "Cod harvest regulations for recreational anglers"
  )
)

## Actors by actor group
actor_groups <- list(
  "Commercial fishers and\ntheir federations" = c(
    "Foreign commercial fishers and their federations",
    "German commercial fishers and their federations"
  ),
  "Politicians/\nagencies" = c(
    "Politicians/agencies at the EU level",
    "Politicians/agencies at the federal government level",
    "Politicians/agencies at the state government level",
    "Politicians/agencies at the local community level"
  ),
  "Nature conservation/\nagricultural actors" = c(
    "Agricultural actors and their federations",
    "Nature conservation actors and their federations"
  ),
  "Scientists" = c(
    "Scientists from the Thuenen Institute",
    "Scientists from other research institutions"
  ),
  "Anglers/recreational fishers\nand their federations" = c(
    "Anglers/recreational fishers and their federations"
  )
)

## Look-up of the group that each factor item and each actor belongs to
factor_group_of <- enframe(factor_groups, name = "group", value = "item") %>%
  unnest(item) %>%
  select(item, group) %>%
  deframe()

actor_group_of <- enframe(actor_groups, name = "group", value = "item") %>%
  unnest(item) %>%
  select(item, group) %>%
  deframe()

## Colours for the factor dimensions and the actor groups
factor_group_colours <- c(
  "Commercial fishery/fishery policies" = "#CC7000",
  "Ecological" = "#1A6B1A",
  "Recreational angler related" = "#36628D"
)

actor_group_colours <- c(
  "Commercial fishers and\ntheir federations" = "#A46A32",
  "Politicians/\nagencies" = "#4C7E80",
  "Nature conservation/\nagricultural actors" = "#7559AF",
  "Scientists" = "#4D4D4D",
  "Anglers/recreational fishers\nand their federations" = "#6F370F"
)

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

## Calculate the weighted statistics
plot1_combined <- prepare_plot_data(dat_q8, q8_items)
plot2_combined <- prepare_plot_data(dat_q9, q9_items)

## Add group membership
plot1_combined$Group <- factor_group_of[plot1_combined$Item]
plot2_combined$Group <- actor_group_of[plot2_combined$Item]

## Order of the factor items from top to bottom of Figure S3
plot1_order <- rev(c(
  "Trawl nets of commercial fishery",
  "Cod harvest by commercial fishery",
  "Level of fishing quotas for commercial fishery",
  "Fisheries policy decisions",
  "Environmental policy decisions",
  "Oxygen content",
  "Nutrient inputs",
  "Spawning/growing conditions for juvenile cod",
  "Baltic Sea habitat quality for cod",
  "Water temperature",
  "Environmental degradation",
  "Climate change effects other than temperature",
  "Food availability for cod",
  "Predation pressure on cod by natural predators",
  "Salinity",
  "Cod management regulations (comm. and rec.)",
  "Cod harvest by recreational anglers",
  "Cod harvest regulations for recreational anglers"
))

plot1_combined$Item <- factor(plot1_combined$Item, levels = plot1_order)

## Order of the actors from top to bottom of Figure S4
plot2_order <- rev(unlist(actor_groups, use.names = FALSE))

plot2_combined$Item <- factor(plot2_combined$Item, levels = plot2_order)

## Colour the y-axis labels by factor dimension and actor group
plot1_colours <- set_names(
  sprintf("<span style='color:%s'>%s</span>", factor_group_colours[factor_group_of[plot1_order]], plot1_order),
  plot1_order
)

plot2_colours <- set_names(
  sprintf("<span style='color:%s'>%s</span>", actor_group_colours[actor_group_of[plot2_order]], plot2_order),
  plot2_order
)

## Data for the colour legends
factor_legend_df <- data.frame(
  Group = factor(names(factor_group_colours), levels = names(factor_group_colours)),
  x = 1,
  y = 1
)

actor_legend_df <- data.frame(
  Group = factor(names(actor_group_colours), levels = names(actor_group_colours)),
  x = 1,
  y = 1
)

## ----------------------------------------------------------------------
## Figure S3: factors
## ----------------------------------------------------------------------

## Legend labels with the unweighted sample sizes
labels_q8 <- c(
  resident = sprintf("Resident anglers (n = %d)", sum(dat_q8$resident == 1)),
  tourist = sprintf("Non-resident anglers (n = %d)", sum(dat_q8$resident == 0)),
  all = sprintf("All anglers (n = %d)", nrow(dat_q8))
)

## One row per item and angler group
plot1_long <- plot1_combined %>%
  pivot_longer(cols = c(Resident_Mean, Tourist_Mean, Total_Mean), names_to = "Group_Type", values_to = "Mean") %>%
  mutate(
    SE = case_when(
      Group_Type == "Resident_Mean" ~ Resident_SE,
      Group_Type == "Tourist_Mean" ~ Tourist_SE,
      TRUE ~ Total_SE
    ),
    Group_Type = factor(
      case_when(
        Group_Type == "Resident_Mean" ~ labels_q8[["resident"]],
        Group_Type == "Tourist_Mean" ~ labels_q8[["tourist"]],
        TRUE ~ labels_q8[["all"]]
      ),
      levels = unname(labels_q8)
    )
  ) %>%
  arrange(desc(Item))

## Create Figure S3. Horizontal lines separate the three factor dimensions
## and asterisks mark significant differences between residents and
## non-residents
p1 <- ggplot(plot1_long, aes(x = Mean, y = Item)) +
  geom_hline(yintercept = c(3.5, 13.5), colour = "black", linewidth = 0.5) +
  geom_path(data = plot1_long %>% filter(Group_Type == labels_q8[["resident"]]),
            aes(group = 1), linetype = "dashed", linewidth = 0.4, colour = "black") +
  geom_path(data = plot1_long %>% filter(Group_Type == labels_q8[["tourist"]]),
            aes(group = 1), linetype = "solid", linewidth = 0.4, colour = "black") +
  geom_path(data = plot1_long %>% filter(Group_Type == labels_q8[["all"]]),
            aes(group = 1), linetype = "dotted", linewidth = 0.4, colour = "grey40") +
  geom_errorbarh(aes(xmin = Mean - SE, xmax = Mean + SE, linetype = Group_Type),
                 height = 0.2, linewidth = 0.4, colour = "black") +
  geom_point(aes(shape = Group_Type, fill = Group_Type), size = 2.5, stroke = 0.8, colour = "black") +
  geom_text(data = plot1_combined %>% filter(significant),
            aes(x = 6.20, y = Item, label = sig_marker),
            size = 10, vjust = 0.75, hjust = 1, colour = "black") +
  geom_point(data = factor_legend_df, aes(x = x, y = y, colour = Group), size = 0, alpha = 0) +
  annotate("text", x = 1, y = -Inf, label = "no contribution", size = 7, vjust = 2.5, hjust = -0.1) +
  annotate("text", x = 6, y = -Inf, label = "sole contribution", size = 7, vjust = 2.5, hjust = 1.1) +
  scale_x_continuous(breaks = 1:6, limits = c(0.8, 6.2)) +
  scale_y_discrete(labels = plot1_colours) +
  scale_shape_manual(values = c(21, 19, 23)) +
  scale_fill_manual(values = c("white", "black", "grey70")) +
  scale_colour_manual(values = factor_group_colours) +
  scale_linetype_manual(values = c("dashed", "solid", "dotted")) +
  labs(x = "", y = "", linetype = "", shape = "", fill = "", colour = "") +
  theme_bw() +
  theme(
    panel.grid.major.y = element_line(colour = "grey85"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.justification = "centre",
    legend.key.width = unit(1.6, "cm"),
    legend.text = element_text(size = 17),
    legend.title = element_text(size = 16),
    legend.box.margin = margin(0, 0, 0, -15, "cm"),
    legend.spacing.y = unit(0.5, "cm"),
    axis.text.x = element_text(size = 17),
    axis.text.y = element_markdown(size = 19),
    plot.margin = margin(5, 10, 30, 5)
  ) +
  guides(
    shape = guide_legend(order = 1, ncol = 3),
    fill = guide_legend(order = 1, ncol = 3),
    linetype = guide_legend(order = 1, ncol = 3),
    colour = guide_legend(order = 2, nrow = 1, byrow = TRUE, override.aes = list(size = 3, alpha = 1))
  )

## Save Figure S3
ggsave(file.path(path_figures, "FigS3_human_factors_residency_weighted.png"), p1, width = 13, height = 10, dpi = 300)

## ----------------------------------------------------------------------
## Figure S4: actors
## ----------------------------------------------------------------------

## Legend labels with the unweighted sample sizes
labels_q9 <- c(
  resident = sprintf("Resident anglers (n = %d)", sum(dat_q9$resident == 1)),
  tourist = sprintf("Non-resident anglers (n = %d)", sum(dat_q9$resident == 0)),
  all = sprintf("All anglers (n = %d)", nrow(dat_q9))
)

## One row per actor and angler group
plot2_long <- plot2_combined %>%
  pivot_longer(cols = c(Resident_Mean, Tourist_Mean, Total_Mean), names_to = "Group_Type", values_to = "Mean") %>%
  mutate(
    SE = case_when(
      Group_Type == "Resident_Mean" ~ Resident_SE,
      Group_Type == "Tourist_Mean" ~ Tourist_SE,
      TRUE ~ Total_SE
    ),
    Group_Type = factor(
      case_when(
        Group_Type == "Resident_Mean" ~ labels_q9[["resident"]],
        Group_Type == "Tourist_Mean" ~ labels_q9[["tourist"]],
        TRUE ~ labels_q9[["all"]]
      ),
      levels = unname(labels_q9)
    )
  ) %>%
  arrange(desc(Item))

## Create Figure S4. Horizontal lines separate the five actor groups
p2 <- ggplot(plot2_long, aes(x = Mean, y = Item)) +
  geom_hline(yintercept = c(1.5, 3.5, 5.5, 9.5), colour = "black", linewidth = 0.5) +
  geom_path(data = plot2_long %>% filter(Group_Type == labels_q9[["resident"]]),
            aes(group = 1), linetype = "dashed", linewidth = 0.4, colour = "black") +
  geom_path(data = plot2_long %>% filter(Group_Type == labels_q9[["tourist"]]),
            aes(group = 1), linetype = "solid", linewidth = 0.4, colour = "black") +
  geom_path(data = plot2_long %>% filter(Group_Type == labels_q9[["all"]]),
            aes(group = 1), linetype = "dotted", linewidth = 0.4, colour = "grey40") +
  geom_errorbarh(aes(xmin = Mean - SE, xmax = Mean + SE, linetype = Group_Type),
                 height = 0.2, linewidth = 0.4, colour = "black") +
  geom_point(aes(shape = Group_Type, fill = Group_Type), size = 2.5, stroke = 0.8, colour = "black") +
  geom_text(data = plot2_combined %>% filter(significant),
            aes(x = 6.20, y = Item, label = sig_marker),
            size = 10, vjust = 0.75, hjust = 1, colour = "black") +
  geom_point(data = actor_legend_df, aes(x = x, y = y, colour = Group), size = 0, alpha = 0) +
  annotate("text", x = 1, y = -Inf, label = "no contribution", size = 7, vjust = 2.5, hjust = -0.1) +
  annotate("text", x = 6, y = -Inf, label = "sole contribution", size = 7, vjust = 2.5, hjust = 1.1) +
  scale_x_continuous(breaks = 1:6, limits = c(0.8, 6.2)) +
  scale_y_discrete(labels = plot2_colours) +
  scale_shape_manual(values = c(21, 19, 23)) +
  scale_fill_manual(values = c("white", "black", "grey70")) +
  scale_colour_manual(values = actor_group_colours) +
  scale_linetype_manual(values = c("dashed", "solid", "dotted")) +
  labs(x = "", y = "", linetype = "", shape = "", fill = "", colour = "") +
  theme_bw() +
  theme(
    panel.grid.major.y = element_line(colour = "grey85"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.justification = "centre",
    legend.key.width = unit(1.6, "cm"),
    legend.text = element_text(size = 17),
    legend.title = element_text(size = 16),
    legend.spacing.y = unit(0.3, "cm"),
    legend.box.margin = margin(0, 0, 0, -16, "cm"),
    axis.text.x = element_text(size = 17),
    axis.text.y = element_markdown(size = 19),
    plot.margin = margin(5, 10, 30, 5)
  ) +
  guides(
    shape = guide_legend(order = 1, ncol = 3),
    fill = guide_legend(order = 1, ncol = 3),
    linetype = guide_legend(order = 1, ncol = 3),
    colour = guide_legend(order = 2, nrow = 1, byrow = TRUE, override.aes = list(size = 3, alpha = 1), keywidth = unit(0.8, "cm"))
  )

## Save Figure S4
ggsave(file.path(path_figures, "FigS4_actors_residency_weighted.png"), p2, width = 13, height = 10, dpi = 300)

## End of script ##
