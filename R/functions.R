create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

#' Create plots
#' @param data Create Plots Counts
#' @returns A plot object
create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(targets::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}
