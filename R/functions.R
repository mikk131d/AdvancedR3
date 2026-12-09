
# Table function
#' Table 1
#'
#' @param data
#'
#' @returns A dataframe/tibble
create_table_descriptive_statistics = function(data) {
  data |>
    dplyr::select(dplyr::where(is.numeric)) |>
    tidyr::pivot_longer(dplyr::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))

}

#' Plot counts
#'
#' @param data
#'
#' @returns A plot object
create_plot_counts = function(data) {
  data |>
    dplyr::select(dplyr::where(is.logical)) |>
    tidyr::pivot_longer(dplyr::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}
