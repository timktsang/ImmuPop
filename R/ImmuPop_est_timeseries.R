#' Estimate population immunity across all time points
#'
#' Runs \code{\link{ImmuPop_est_timepoint}} at each time point in the data and
#' returns the combined results. Time points that do not contain all age groups
#' are automatically excluded.
#'
#' @name ImmuPop_est_timeseries
#' @param df_long A data frame containing individual data for all time points.
#'   Must have been processed by \code{\link{generate_data}} first.
#' @param protect_c Numeric vector indicating the protection effect for children.
#' @param protect_a Numeric vector indicating the protection effect for adults.
#' @param age_prop Numeric vector of age group proportions in the population.
#' @param contact_matrix Numeric matrix of contact rates between age groups.
#' @param sim_num The number of bootstrap simulations to run (default = 500).
#' @param seed Optional integer seed for reproducibility (default = NULL).
#' @param child_groups Integer vector of age-group positions that receive
#'   \code{protect_c}; every other group receives \code{protect_a}. Age groups
#'   are numbered in the order of the levels of \code{agegp1}, i.e. the order of
#'   \code{cut_age}. Defaults to \code{1L}, the youngest group, which is what
#'   earlier versions assumed. Set it explicitly when \code{cut_age} splits
#'   children across more than one group, e.g. \code{child_groups = 1:2} for
#'   \code{cut_age = c(0, 5, 18, 65, 100)}.
#' @return A data frame with four rows per time point (one per estimator).
#'   Columns: \code{estimator}, \code{time}, \code{value}, \code{CI_lwr},
#'   \code{CI_upr}. Only time points that contain all age groups are included.
#'   Pass directly to \code{\link{plot_estimates}} for a grouped forest plot.
#' @export
#' @examples
#' \donttest{
#' data("ImmuPop_raw_data")
#' df <- generate_data(ImmuPop_raw_data, cut_age = c(0, 18, 100))
#'
#' # Restricted to the first 20 time points to keep this example quick; drop the
#' # subset to estimate the whole series.
#' df <- df[df$time %in% head(sort(unique(df$time)), 20), ]
#'
#' result <- ImmuPop_est_timeseries(
#'   df_long        = df,
#'   protect_c      = c(0, 0.2, 0.3, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75),
#'   protect_a      = c(0, 0.2, 0.3, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75),
#'   age_prop       = c(0.2, 0.8),
#'   contact_matrix = matrix(c(22, 16, 28, 120), nrow = 2, byrow = TRUE),
#'   sim_num        = 100, seed = 42
#' )
#' head(result)
#' }
ImmuPop_est_timeseries <- function(df_long, protect_c, protect_a, age_prop, contact_matrix, sim_num = 500, seed = NULL, child_groups = 1L) {
  if (!is.null(seed)) set.seed(seed)

  # Ages outside cut_age give agegp1 = NA. Drop those rows up front: counting
  # NA as an age group below would let a time point with too few real groups
  # pass the filter, and the per-time-point validator would then abort the
  # whole series over rows that belong to no age group at all.
  n_na_agegp <- sum(is.na(df_long$agegp1))
  if (n_na_agegp > 0) {
    warning(sprintf(paste0("%d row(s) have an 'age' outside the range of 'cut_age' ",
                           "(agegp1 = NA) and were excluded. Widen 'cut_age' to keep them."),
                    n_na_agegp), call. = FALSE)
    df_long <- df_long[!is.na(df_long$agegp1), , drop = FALSE]
    if (nrow(df_long) == 0)
      stop("No rows remain after excluding ages outside the range of 'cut_age'.",
           call. = FALSE)
  }

  count_agegps_num <- df_long %>%
    group_by(time) %>%
    dplyr::summarise(count = length(unique(agegp1)))
  time_filter <- count_agegps_num$time[count_agegps_num$count >= length(age_prop)]
  time_vec <- sort(time_filter)
  if (length(time_vec) == 0)
    stop(sprintf(paste0("No time point contains all %d age group(s). Check 'cut_age' and ",
                        "'age_prop', or estimate at a single time point instead."),
                 length(age_prop)), call. = FALSE)

  # Loop through each time point
  result_all <- lapply(time_vec, function(t) {
    df <- df_long %>% filter(time == t)

    # Estimate immunity at each time point
    result_t <- ImmuPop_est_timepoint(df,
      protect_c = protect_c, protect_a = protect_a,
      age_prop = age_prop, contact_matrix = contact_matrix,
      sim_num = sim_num, child_groups = child_groups
    ) %>%
      mutate(time = t)

    return(result_t)
  })

  # Combine results from all time points
  result <- bind_rows(result_all) %>%
    dplyr::arrange(estimator, time) %>%
    dplyr::select(estimator, time, value, CI_lwr, CI_upr)

  .new_ImmuPop_result(result, type = "timeseries")
}
