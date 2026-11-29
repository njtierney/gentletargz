# Fewer startup messages, so tar_make() mostly says what it's doing
options(
  tidyverse.quiet = TRUE,
  readr.show_col_types = FALSE,
  dplyr.summarise.inform = FALSE
)

library(fs)
library(tarchetypes)
library(targets)
library(tidyverse)

# {conflicted} goes last so errors appear when two packages share a name
library(conflicted)
conflicts_prefer(dplyr::filter, .quiet = TRUE)
