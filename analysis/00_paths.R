## ----------------------------------------------------------------------
## Shared repository paths – source this at the start of every script
## Project: responsibility_cod_closure
## ----------------------------------------------------------------------
## Install 'here' package if not already installed
## install.packages('here')
library(here)

## Path handling
path_data          <- here("data")               ## Main data folder
path_analysis      <- here("analysis")           ## Analysis scripts folder
path_figures       <- here("output", "figures")  ## Figures output
path_tables        <- here("output", "tables")   ## Tables output

## Create directories if they don't exist
dir.create(path_data,     recursive = TRUE, showWarnings = FALSE)
dir.create(path_analysis, recursive = TRUE, showWarnings = FALSE)
dir.create(path_figures,  recursive = TRUE, showWarnings = FALSE)
dir.create(path_tables,   recursive = TRUE, showWarnings = FALSE)

## End of path handling code ##
