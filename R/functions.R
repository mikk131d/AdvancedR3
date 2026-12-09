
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
