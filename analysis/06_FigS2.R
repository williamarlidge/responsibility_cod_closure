## ----------------------------------------------------------------------
## Figure S2 – flow diagram of survey responses and sample sizes
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------

## Clear workspace
rm(list = ls())

## Source paths script
source(here::here("analysis", "00_paths.R"))

## Load packages
library(tidyverse)

## Read main data (one row per respondent to the second-wave survey)
dat <- read.csv(file.path(path_data, "angler_causal_responsibility_raw.csv"))

## Number of anglers invited. Invited anglers who did not respond are not
## in the data file, so this number is entered by hand
n_invited <- 1172

## Sample sizes at each step
n_responded <- nrow(dat)
n_weighted <- sum(!is.na(dat$weights_Dieter_w2_alle))
n_factors <- sum(dat$Q8check == 1)
n_actors <- sum(dat$Q9check == 1)

cat(sprintf("Invited: %d\n", n_invited))
cat(sprintf("Responded: %d (%.1f%%)\n", n_responded, 100 * n_responded / n_invited))
cat(sprintf("Excluded (incomplete data): %d\n", n_responded - n_weighted))
cat(sprintf("Successfully weighted: %d\n", n_weighted))
cat(sprintf("Analysed, factor question: %d (%d missing)\n", n_factors, n_weighted - n_factors))
cat(sprintf("Analysed, actor question: %d (%d missing)\n", n_actors, n_weighted - n_actors))

## Create flow diagram using ggplot2
flow_diagram <- ggplot() +
  ## Set up blank canvas
  xlim(0, 10) + ylim(0, 10) +
  theme_void() +

  ## Add text nodes - split into bold labels and regular numbers
  annotate("text", x = 5, y = 9.7, label = "Invited", size = 5.5, fontface = "bold") +
  annotate("text", x = 5, y = 9.3, label = paste("n =", format(n_invited, big.mark = ",")), size = 5.5) +

  annotate("text", x = 5, y = 7.7, label = "Responded", size = 5.5, fontface = "bold") +
  annotate("text", x = 5, y = 7.3, label = sprintf("n = %d (%.1f%%)", n_responded, 100 * n_responded / n_invited), size = 5.5) +

  annotate("text", x = 5, y = 5.2, label = "Successfully weighted", size = 5.5, fontface = "bold") +
  annotate("text", x = 5, y = 4.8, label = paste("n =", n_weighted), size = 5.5) +

  annotate("text", x = 2, y = 1.9, label = "Analysed", size = 5.5, fontface = "bold") +
  annotate("text", x = 2, y = 1.5, label = "(Attribution to human factors Q)", size = 5.5) +
  annotate("text", x = 2, y = 1.1, label = paste("n =", n_factors), size = 5.5) +

  annotate("text", x = 8, y = 1.9, label = "Analysed", size = 5.5, fontface = "bold") +
  annotate("text", x = 8, y = 1.5, label = "(Attribution to actors Q)", size = 5.5) +
  annotate("text", x = 8, y = 1.1, label = paste("n =", n_actors), size = 5.5) +

  ## Add edge labels
  annotate("text", x = 5.5, y = 6.25, label = paste0(n_responded - n_weighted, " excluded:\nincomplete data"), size = 5.5, hjust = 0) +
  annotate("text", x = 1.1, y = 4, label = paste0("Attribution to human factors Q\n", n_weighted - n_factors, " missing"), size = 5.5) +
  annotate("text", x = 8.6, y = 4, label = paste0("Attribution to actors Q\n", n_weighted - n_actors, " missing"), size = 5.5) +

  ## Straight arrows
  geom_segment(aes(x = 5, y = 9, xend = 5, yend = 8),
               arrow = arrow(length = unit(0.3, "cm")), linewidth = 0.5, colour = "grey40") +
  geom_segment(aes(x = 5, y = 7, xend = 5, yend = 5.5),
               arrow = arrow(length = unit(0.3, "cm")), linewidth = 0.5, colour = "grey40") +

  ## Curved arrows starting from left and right of centre
  annotate(geom = "curve", x = 4.2, y = 4.5, xend = 2, yend = 2.2, curvature = 0.4,
           arrow = arrow(length = unit(0.3, "cm")), linewidth = 0.5, colour = "grey40") +
  annotate(geom = "curve", x = 5.8, y = 4.5, xend = 8, yend = 2.2, curvature = -0.4,
           arrow = arrow(length = unit(0.3, "cm")), linewidth = 0.5, colour = "grey40")

## Display in RStudio viewer
print(flow_diagram)

## Save as PDF
ggsave(file.path(path_figures, "FigS2.pdf"), flow_diagram, width = 10, height = 8)

## Save as PNG
ggsave(file.path(path_figures, "FigS2.png"), flow_diagram, width = 10, height = 8, dpi = 300)

## End of script ##
