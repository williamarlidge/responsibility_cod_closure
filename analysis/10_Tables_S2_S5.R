## ----------------------------------------------------------------------
## Tables S2 to S5 – principal component analyses of the factor and actor
## items, medians by residency, and correlations between the composite
## scores (added at the R2 revision, Oct 2026)
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)
library(psych)
library(GPArotation)
library(flextable)
library(officer)

## Read main data and add residency variable
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))
dat <- dat %>% mutate(resident = ifelse(bund %in% c(8, 15), "Resident anglers", "Non-resident anglers"))

## Keep respondents who answered the factor question (Q8; n = 631) and
## the actor question (Q9; n = 621)
dat_q8 <- dat %>% filter(Q8check == 1)
dat_q9 <- dat %>% filter(Q9check == 1)

## Factor items and their labels, in the order used in Table 1
factor_items <- c(
  f_Q_8A3_1  = "Trawl nets of commercial fishery",
  f_Q_8A1_1  = "Cod harvest by commercial fishery",
  f_Q_8A4_1  = "Level of fishing quotas for commercial fishery",
  f_Q_8A18_1 = "Fisheries policy decisions",
  f_Q_8A19_1 = "Environmental policy decisions",
  f_Q_8A12_1 = "Oxygen content",
  f_Q_8A17_1 = "Nutrient inputs",
  f_Q_8A8_1  = "Spawning/growing conditions for juvenile cod",
  f_Q_8A7_1  = "Baltic Sea habitat quality for cod",
  f_Q_8A13_1 = "Water temperature",
  f_Q_8A16_1 = "Environmental degradation",
  f_Q_8A14_1 = "Climate change effects other than temperature",
  f_Q_8A9_1  = "Predation pressure on cod by natural predators",
  f_Q_8A10_1 = "Food availability for cod",
  f_Q_8A11_1 = "Salinity",
  f_Q_8A6_1  = "Cod management regulations (comm. and rec.)",
  f_Q_8A2_1  = "Cod harvest by recreational anglers",
  f_Q_8A5_1  = "Cod harvest regulations for recreational anglers"
)

## Factor items by dimension
factor_dims <- list(
  "Commercial fishery / fishery policies" = c("f_Q_8A3_1", "f_Q_8A1_1", "f_Q_8A4_1", "f_Q_8A18_1", "f_Q_8A19_1"),
  "Ecological" = c("f_Q_8A12_1", "f_Q_8A17_1", "f_Q_8A8_1", "f_Q_8A7_1", "f_Q_8A13_1",
                   "f_Q_8A16_1", "f_Q_8A14_1", "f_Q_8A9_1", "f_Q_8A10_1", "f_Q_8A11_1"),
  "Recreational angler related" = c("f_Q_8A6_1", "f_Q_8A2_1", "f_Q_8A5_1")
)

## Actor items and their labels, in the order used in Table 2
actor_items <- c(
  f_Q_9A8_1  = "Foreign commercial fishers and their federations",
  f_Q_9A7_1  = "German commercial fishers and their federations",
  f_Q_9A4_1  = "Politicians/agencies at the EU level",
  f_Q_9A3_1  = "Politicians/agencies at the federal government level",
  f_Q_9A2_1  = "Politicians/agencies at the state government level",
  f_Q_9A1_1  = "Politicians/agencies at the community level",
  f_Q_9A6_1  = "Agricultural actors and their federations",
  f_Q_9A5_1  = "Nature conservation actors and their federations",
  f_Q_9A10_1 = "Scientists from the Thünen Institute",
  f_Q_9A11_1 = "Scientists from other research institutions",
  f_Q_9A9_1  = "Anglers/recreational fishers and their federations"
)

## Actor items by actor group
actor_groups <- list(
  "Commercial fishers and their federations" = c("f_Q_9A8_1", "f_Q_9A7_1"),
  "Politicians/agencies" = c("f_Q_9A4_1", "f_Q_9A3_1", "f_Q_9A2_1", "f_Q_9A1_1"),
  "Nature conservation/agricultural actors" = c("f_Q_9A6_1", "f_Q_9A5_1"),
  "Scientists" = c("f_Q_9A10_1", "f_Q_9A11_1"),
  "Anglers/recreational fishers and their federations" = c("f_Q_9A9_1")
)

## Short actor group labels for the column headings of Tables S4 and S5
actor_short <- c(
  "Commercial fishers and their federations" = "Commercial fishers",
  "Politicians/agencies" = "Politicians/agencies",
  "Nature conservation/agricultural actors" = "Nature conservation/agricultural actors",
  "Scientists" = "Scientists",
  "Anglers/recreational fishers and their federations" = "Anglers/recreational fishers"
)

## Look-up of the dimension or group that each item was assigned to
assigned_dim <- setNames(rep(names(factor_dims), lengths(factor_dims)), unlist(factor_dims))
assigned_grp <- setNames(rep(names(actor_groups), lengths(actor_groups)), unlist(actor_groups))

## Save a table as a .csv file and as a Word document
write_table <- function(df, stem, caption, note = NULL, widths = NULL, loading_rows = NULL) {
  write.csv(df, file.path(path_tables, paste0(stem, ".csv")), row.names = FALSE)

  caption_text <- as_paragraph(as_chunk(caption, props = fp_text(font.family = "Arial", font.size = 10)))
  ft <- flextable(df) %>%
    font(fontname = "Arial", part = "all") %>%
    fontsize(size = 9, part = "all") %>%
    align(j = 1, align = "left", part = "all") %>%
    align(j = 2:ncol(df), align = "right", part = "all") %>%
    padding(padding.top = 1, padding.bottom = 1, part = "all") %>%
    set_caption(caption = caption_text, align_with_table = FALSE) %>%
    autofit()

  ## Set column widths (cm) where supplied
  if(!is.null(widths)) {
    for(j in seq_along(widths)) {
      ft <- width(ft, j = j, width = widths[j], unit = "cm")
    }
  }

  ## Set loadings of 0.40 or above (columns 3 to 5) in bold where the
  ## rows holding the loadings are supplied
  if(!is.null(loading_rows)) {
    for(j in 3:5) {
      ft <- bold(ft, i = loading_rows[abs(as.numeric(df[loading_rows, j])) >= 0.40], j = j, part = "body")
    }
  }

  ## Add the table note where supplied
  if(!is.null(note)) {
    ft <- add_footer_lines(ft, values = note) %>%
      font(fontname = "Arial", part = "footer") %>%
      fontsize(size = 9, part = "footer")
  }

  save_as_docx(ft, path = file.path(path_tables, paste0(stem, ".docx")))
  invisible(ft)
}

## Correlation and Spearman–Brown coefficient for a two-item group
two_item_reliability <- function(x) {
  r <- cor(x[, 1], x[, 2], use = "pairwise")
  c(r = r, spearman_brown = 2 * r / (1 + r))
}

## p-value as text for the table notes
note_p <- function(p) {
  ifelse(p < 0.001, "p<0.001", sprintf("p=%.3f", p))
}

## Median [interquartile range] (minimum–maximum) as text. Items are shown
## without trailing zeros (4, 3.5) and composites with two decimals (4.40)
med_iqr_range <- function(x, composite = FALSE) {
  x <- x[!is.na(x)]
  f <- function(v) {
    if(composite) sprintf("%.2f", v) else sub("\\.?0+$", "", sprintf("%.2f", v))
  }
  sprintf("%s [%s–%s] (%s–%s)", f(median(x)), f(quantile(x, .25)), f(quantile(x, .75)), f(min(x)), f(max(x)))
}

## ----------------------------------------------------------------------
## Table S2: principal component analysis of the 18 factor items
## (unweighted, complete cases)
## ----------------------------------------------------------------------

## Complete cases and their correlation matrix
X <- dat_q8[, names(factor_items)]
X <- X[complete.cases(X), ]
n_efa <- nrow(X)
R <- cor(X)

## Sampling adequacy, sphericity and eigenvalues
kmo <- KMO(R)
bart <- cortest.bartlett(R, n = n_efa)
eig <- eigen(R)$values

## Parallel analysis
set.seed(1)
pa <- fa.parallel(X, fa = "pc", n.iter = 500, plot = FALSE, quant = .95)

## Three components with varimax rotation
pc3 <- principal(X, nfactors = 3, rotate = "varimax")
L <- unclass(pc3$loadings)

## Name each component by the dimension whose items load highest on it,
## then put the components in a fixed order
comp_names <- map_chr(1:3, function(k) {
  items <- rownames(L)[abs(L[, k]) >= 0.40]
  names(which.max(table(assigned_dim[items])))
})
colnames(L) <- comp_names
L <- L[, names(factor_dims)]

## Cronbach's alpha, rotated sums of squared loadings and % of variance
alphas <- map_dbl(factor_dims, function(v) psych::alpha(dat_q8[, v], check.keys = FALSE)$total$raw_alpha)
ss <- colSums(L^2)
pv <- 100 * ss / ncol(X)

## Loadings and communalities
tableS2 <- data.frame(
  Item = factor_items[rownames(L)],
  `Assigned dimension` = assigned_dim[rownames(L)],
  apply(L, 2, sprintf, fmt = "%.2f"),
  h2 = sprintf("%.2f", pc3$communality[rownames(L)]),
  check.names = FALSE,
  row.names = NULL
)
colnames(tableS2)[3:5] <- names(factor_dims)

## Add the summary rows
tableS2 <- rbind(
  tableS2,
  data.frame(Item = "Eigenvalue (rotated sums of squared loadings)", `Assigned dimension` = "",
             t(setNames(sprintf("%.2f", ss), names(factor_dims))), h2 = "", check.names = FALSE),
  data.frame(Item = "% of variance", `Assigned dimension` = "",
             t(setNames(sprintf("%.1f", pv), names(factor_dims))), h2 = "", check.names = FALSE),
  data.frame(Item = "Cronbach's α", `Assigned dimension` = "",
             t(setNames(sprintf("%.2f", alphas), names(factor_dims))), h2 = "", check.names = FALSE)
)
colnames(tableS2)[6] <- "h²"

## Caption and note
cap_S2 <- sprintf(
  "Table S2. Rotated component loadings (principal component analysis, varimax rotation) and communalities (h²) for the 18 factor items (unweighted; n=%d). Loadings ≥0.40 are in bold.",
  n_efa
)
note_S2 <- sprintf(
  "Note. Kaiser–Meyer–Olkin measure=%.2f; Bartlett's test of sphericity χ²(%d)=%.1f, %s; eigenvalues of the unrotated components: %s. %s components were retained on the basis of parallel analysis (see S2). Items are listed in the order of Table 1 of the main text; \"Assigned dimension\" gives the composite to which the item contributes in the main analyses.",
  kmo$MSA, bart$df, bart$chisq, note_p(bart$p.value), paste(sprintf("%.2f", eig), collapse = ", "),
  c("One", "Two", "Three", "Four", "Five")[pa$ncomp]
)

## Save Table S2
write_table(tableS2, "table_S2_efa_loadings", cap_S2, note_S2, widths = c(6.5, 3.2, 2.4, 2.0, 2.4, 1.2),
            loading_rows = seq_along(factor_items))

## Print the diagnostics
cat("\nTable S2 diagnostics\n")
cat(sprintf("n = %d; KMO = %.3f (item range %.2f-%.2f); Bartlett chi2(%d) = %.1f, p = %.3g\n",
            n_efa, kmo$MSA, min(kmo$MSAi), max(kmo$MSAi), bart$df, bart$chisq, bart$p.value))
cat("Eigenvalues:", round(eig, 2), "| Kaiser components:", sum(eig > 1), "| parallel analysis:", pa$ncomp, "\n")
cat("Variance explained (3 components):", round(pv, 1), "| cumulative", round(sum(pv), 1), "\n")
cat("Cronbach's alpha:", round(alphas, 2), "\n")

## Sensitivity check: pairwise comparisons between the three dimensions
## (Cohen's d and Wilcoxon p-value) for a given set of ecological items
pairwise_d <- function(eco_items) {
  commercial <- rowMeans(dat_q8[, factor_dims[[1]]])
  ecological <- rowMeans(dat_q8[, eco_items])
  recreational <- rowMeans(dat_q8[, factor_dims[[3]]])

  compare <- function(x, y) {
    d <- x - y
    c(d = mean(d) / sd(d), p = wilcox.test(x, y, paired = TRUE, exact = FALSE)$p.value)
  }

  rbind(
    `comm vs eco` = compare(commercial, ecological),
    `comm vs rec` = compare(commercial, recreational),
    `eco vs rec` = compare(ecological, recreational)
  )
}

cat("\nSensitivity: Cohen's d (Wilcoxon p) with all 10 ecological items vs. excluding predation:\n")
print(round(cbind(
  all = pairwise_d(factor_dims[[2]])[, "d"],
  no_predation = pairwise_d(setdiff(factor_dims[[2]], "f_Q_8A9_1"))[, "d"]
), 2))

## Spread of ratings within respondents
eco <- dat_q8[, factor_dims[[2]]]
cat(sprintf("Median within-respondent SD: ecological %.2f, commercial %.2f, recreational %.2f; identical score on all 10 ecological items: %.1f%%\n",
            median(apply(eco, 1, sd)),
            median(apply(dat_q8[, factor_dims[[1]]], 1, sd)),
            median(apply(dat_q8[, factor_dims[[3]]], 1, sd)),
            100 * mean(apply(eco, 1, function(r) length(unique(r)) == 1))))

## ----------------------------------------------------------------------
## Table S3: medians [interquartile range] (range), unweighted, for all
## anglers and by residency
## ----------------------------------------------------------------------

## One table row for an item or a composite score
median_row <- function(label, x, resident, composite = FALSE) {
  data.frame(
    Item = label,
    All = med_iqr_range(x, composite),
    Resident = med_iqr_range(x[resident == "Resident anglers"], composite),
    `Non-resident` = med_iqr_range(x[resident == "Non-resident anglers"], composite),
    check.names = FALSE
  )
}

## Heading row, then for each group the composite (where the group has
## more than one item) followed by its items
block <- function(d, items, groups, label_all) {
  heading <- data.frame(Item = label_all, All = "", Resident = "", `Non-resident` = "", check.names = FALSE)

  group_rows <- map_dfr(names(groups), function(g) {
    v <- groups[[g]]
    item_rows <- map_dfr(v, function(it) median_row(paste0("   ", items[[it]]), d[[it]], d$resident))
    if(length(v) > 1) {
      composite_row <- median_row(paste0(g, " (composite)"), rowMeans(d[, v]), d$resident, composite = TRUE)
      rbind(composite_row, item_rows)
    } else {
      item_rows
    }
  })

  rbind(heading, group_rows)
}

heading_q8 <- sprintf("Factors (n=%d; residents %d, non-residents %d)",
                      nrow(dat_q8), sum(dat_q8$resident == "Resident anglers"), sum(dat_q8$resident == "Non-resident anglers"))
heading_q9 <- sprintf("Actors (n=%d; residents %d, non-residents %d)",
                      nrow(dat_q9), sum(dat_q9$resident == "Resident anglers"), sum(dat_q9$resident == "Non-resident anglers"))

tableS3 <- rbind(
  block(dat_q8, factor_items, factor_dims, heading_q8),
  block(dat_q9, actor_items, actor_groups, heading_q9)
)
colnames(tableS3) <- c("Item / composite", "All anglers", "Resident anglers", "Non-resident anglers")

## Save Table S3
write_table(
  tableS3, "table_S3_medians_iqr",
  "Table S3. Medians [interquartile range] (minimum–maximum) of German cod anglers' attributions of causal responsibility to factors and actors (six-point scale; unweighted), overall and by residency. Composite scores are within-respondent means of the constituent items.",
  "Note. For a definition of resident versus non-resident anglers see the main text. Weighted means, standard deviations and relative frequencies of ratings 1–3 versus 4–6 for the same items appear in the main text (Tables 1 and 2).",
  widths = c(7.5, 3.5, 3.5, 3.5)
)

## ----------------------------------------------------------------------
## Table S4: principal component analysis of the 11 actor items and
## reliability of the a priori actor groups
## ----------------------------------------------------------------------

## Complete cases and their correlation matrix
Y <- dat_q9[, names(actor_items)]
Y <- Y[complete.cases(Y), ]
Ra <- cor(Y)

## Sampling adequacy, sphericity and eigenvalues
kmo_a <- KMO(Ra)
bart_a <- cortest.bartlett(Ra, n = nrow(Y))
eig_a <- eigen(Ra)$values

## Components with an eigenvalue above 1, with varimax rotation
pca <- principal(Y, nfactors = sum(eig_a > 1), rotate = "varimax")
La <- unclass(pca$loadings)

## Label each component by the group whose items load highest on it
comp_a <- map_chr(seq_len(ncol(La)), function(k) {
  items <- rownames(La)[abs(La[, k]) >= 0.60]
  names(which.max(table(assigned_grp[items])))
})
colnames(La) <- paste0("PC", seq_len(ncol(La)), " ", actor_short[comp_a])

## Reliability of the groups with more than one item: Spearman–Brown
## coefficient for two items, Cronbach's alpha otherwise
rel <- map_dbl(actor_groups[lengths(actor_groups) > 1], function(v) {
  if(length(v) == 2) {
    two_item_reliability(dat_q9[, v])[["spearman_brown"]]
  } else {
    psych::alpha(dat_q9[, v])$total$raw_alpha
  }
})

## Rotated sums of squared loadings and % of variance
ss_a <- colSums(La^2)
pv_a <- 100 * ss_a / ncol(Y)

## Loadings and communalities
tableS4 <- data.frame(
  `Actor item` = actor_items[rownames(La)],
  `A priori group` = assigned_grp[rownames(La)],
  apply(La, 2, sprintf, fmt = "%.2f"),
  h2 = sprintf("%.2f", pca$communality[rownames(La)]),
  check.names = FALSE,
  row.names = NULL
)

## Add the summary rows
tableS4 <- rbind(
  tableS4,
  data.frame(`Actor item` = "Eigenvalue (rotated sums of squared loadings)", `A priori group` = "",
             t(setNames(sprintf("%.2f", ss_a), colnames(La))), h2 = "", check.names = FALSE),
  data.frame(`Actor item` = "% of variance", `A priori group` = "",
             t(setNames(sprintf("%.1f", pv_a), colnames(La))), h2 = "", check.names = FALSE)
)
colnames(tableS4)[6] <- "h²"

## Caption and note
cap_S4 <- sprintf(
  "Table S4. Rotated component loadings (principal component analysis, varimax rotation) and communalities (h²) for the 11 actor items (unweighted; n=%d), with the a priori group used in the main analyses. Loadings ≥0.40 are in bold.",
  nrow(Y)
)
note_S4 <- sprintf(
  "Note. Kaiser–Meyer–Olkin measure=%.2f; Bartlett's test of sphericity χ²(%d)=%.1f, %s; eigenvalues of the unrotated components: %s. Reliability of the a priori groups: commercial fishers, Spearman–Brown coefficient=%.2f; politicians/agencies, Cronbach's α=%.2f; scientists, Spearman–Brown coefficient=%.2f; nature conservation/agricultural actors, Spearman–Brown coefficient=%.2f.",
  kmo_a$MSA, bart_a$df, bart_a$chisq, note_p(bart_a$p.value), paste(sprintf("%.2f", eig_a), collapse = ", "),
  rel[["Commercial fishers and their federations"]], rel[["Politicians/agencies"]],
  rel[["Scientists"]], rel[["Nature conservation/agricultural actors"]]
)

## Save Table S4
write_table(tableS4, "table_S4_actor_pca", cap_S4, note_S4, widths = c(6.5, 4.0, 2.2, 2.2, 2.2, 1.2),
            loading_rows = seq_along(actor_items))

## Print the diagnostics
cat("\nTable S4 diagnostics\n")
cat(sprintf("n = %d; KMO = %.2f; eigenvalues: %s; variance explained %.1f%%\n",
            nrow(Y), kmo_a$MSA, paste(round(eig_a, 2), collapse = ", "), sum(pv_a)))
print(round(rel, 2))

## ----------------------------------------------------------------------
## Table S5: Spearman correlations between the composite scores, for
## respondents who answered both the factor and the actor question
## ----------------------------------------------------------------------

d_both <- dat %>% filter(Q8check == 1, Q9check == 1)

## Composite scores (within-respondent means of the items)
dim_scores <- sapply(factor_dims, function(v) rowMeans(d_both[, v]))
grp_scores <- sapply(actor_groups, function(v) if(length(v) > 1) rowMeans(d_both[, v]) else d_both[[v]])
colnames(grp_scores) <- unname(actor_short[colnames(grp_scores)])

## Asterisks for the p-value
stars <- function(p) {
  case_when(
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )
}

## Correlation between one factor dimension and one actor group as text
cor_label <- function(dimension, group) {
  ct <- suppressWarnings(cor.test(dim_scores[, dimension], grp_scores[, group], method = "spearman"))
  sprintf("%.2f%s", ct$estimate, stars(ct$p.value))
}

## One row per factor dimension and one column per actor group
tableS5 <- sapply(colnames(dim_scores), function(dimension) {
  sapply(colnames(grp_scores), function(group) cor_label(dimension, group))
})
tableS5 <- as.data.frame(t(tableS5))
tableS5 <- cbind(`Factor dimension` = rownames(tableS5), tableS5)
rownames(tableS5) <- NULL

## Save Table S5
write_table(
  tableS5, "table_S5_composite_correlations",
  sprintf("Table S5. Spearman rank correlations between the three factor dimensions and the five actor groups (composite scores; unweighted; n=%d respondents who rated both factors and actors).", nrow(d_both)),
  "Note. * p<0.05; ** p<0.01; *** p<0.001 (uncorrected). Composite scores are within-respondent means of the constituent items; anglers/recreational fishers is a single item.",
  widths = c(5.0, 2.6, 2.6, 3.2, 2.4, 2.8)
)

cat("\nTable S5\n")
print(tableS5, row.names = FALSE)

cat("\nTables S2 to S5 saved to", path_tables, "\n")

## End of script ##
