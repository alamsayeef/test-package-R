#' Computes a tidy correlation
#'
#' a more detailed explaination goes here
#'
#' @param data input data set
#' @param var1 name of the variable 1 (unquoted)
#' @param var2 name of the variable 2 (unquoted)
#'
#' @returns A tibble with the pearson correlation and p-value
#' @export
#'
#' @examples
#' compute_corr(data = faithful, var1 = eruptions, var2 = waiting)
#'
#' @importFrom rlang .data

compute_corr <- function(data, var1, var2){
  # compute correlations
  stats::cor.test(
    x = data %>% dplyr::pull({{var1}}),
    y = data %>% dplyr::pull({{var2}})
  ) %>%
    # tidy up results
    broom::tidy() %>%
    # retain and rename the relevant bits
    dplyr::select(
      correlation = .data$estimate,
      pval = .data$p.value
    )
}
