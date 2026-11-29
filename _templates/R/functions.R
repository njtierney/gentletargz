# One function for each step. Name it for what it does, and name its arguments
# after the objects you give it

# tidy_your_data <- function(raw_data) {
#   raw_data |>
#     rename(___ = ___) |>
#     filter(___)
# }

# plot_summary <- function(tidy_data) {
#   ggplot(tidy_data, aes(x = ___, y = ___)) +
#     geom_point()
# }

# Write a CSV and return its path, so tar_file() can watch it
write_csv_path <- function(x, path) {
  dir_create(path_dir(path))
  write_csv(x, path)
  path
}
