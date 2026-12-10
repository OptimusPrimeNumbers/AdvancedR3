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


# model <- outcome_death ~ score2_10y
# data <- cv_risk

#' one model for all and all for one model
#'
#' @param data cv risk
#' @param model variables
#'
#' @returns a table obejct
fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      dplyr::across(tidyselect::where(is.numeric), \(x) as.vector(scale(x)))
    )
  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  )
  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = tidyselect::everything()
    )
}



#' one function
#'
#' @param data the data frame to fit the data
#'
#' @returns a data fram with results from all models
fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  ) |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    ) |>
    dplyr::filter(stringr::str_detect(predictor, term)) |>
    dplyr::select(-term, -statistic, -p.value)
}
