create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

#' Create plots
#'
#' @param data Create Plots Counts
#' @returns A plot object
create_plot_counts <- function(data) {
  data |>
    dplyr::select(where(is.logical)) |>
    tidyr::pivot_longer(targets::everything()) |>
    ggplot2::ggplot(aes(x = value)) +
    geom_bar() +
    facet_wrap(vars(name))
}
