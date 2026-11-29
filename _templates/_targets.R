# Your question, in one line
#
# From the top of the project:
#   tar_make()          run whatever is out of date
#   tar_visnetwork()    see the pipeline as a graph
#   tar_outdated()      list what would run again
#   tar_load(name)      load a target into your session
#
# The targets manual: https://books.ropensci.org/targets/

# ---- setup ----
source("packages.R")
tar_source("R")

tar_assign({
  # Uncomment a step, and change it to suit your analysis
  #
  # ---- read ----
  # Paths relative to the project root, not here()
  # raw_data_path <- "data-raw/your-data.csv" |> tar_file()
  #
  # raw_data <- read_csv(raw_data_path) |> tar_target()
  #
  # ---- tidy ----
  # tidy_data <- tidy_your_data(raw_data) |> tar_target()
  #
  # ---- plots ----
  # gg_summary <- plot_summary(tidy_data) |> tar_target()
  #
  # ---- outputs ----
  # tidy_data_csv <- tidy_data |>
  #   write_csv_path("output/tidy-data.csv") |>
  #   tar_file()
  #
  # report <- tar_quarto(path = "docs/report.qmd")
})
