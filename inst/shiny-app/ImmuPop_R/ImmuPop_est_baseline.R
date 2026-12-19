#' Estimate pre-epidemic baseline immunity across epidemic groups
#'
#' Runs \code{\link{ImmuPop_est_timepoint}} separately for each epidemic group
#' (\code{epi}) in the baseline data and combines the results. Use this to
#' compare pre-season immunity across multiple epidemics before analysing
#' transmission.
#'
#' @name ImmuPop_est_baseline
#' @param df_baseline A data frame containing baseline (pre-epidemic) serology
#'   data, filtered to rows where \code{baseline == "yes"}. Must have been
#'   processed by \code{\link{generate_data}} first. Must contain an
#'   \code{epi} column identifying each epidemic group.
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
#' @return A data frame with four rows per epidemic group (one per estimator).
#'   Columns: \code{estimator}, \code{epi}, \code{value}, \code{CI_lwr},
#'   \code{CI_upr}. Pass directly to \code{\link{plot_estimates}} for a
#'   grouped forest plot.
#' @export
#' @examples
#' \donttest{
#' data("ImmuPop_raw_data")
#' df    <- generate_data(ImmuPop_raw_data, cut_age = c(0, 18, 100))
#' df_bl <- df[df$baseline == "yes", ]
#'
#' result <- ImmuPop_est_baseline(
#'   df_baseline    = df_bl,
#'   protect_c      = c(0, 0.2, 0.3, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75),
#'   protect_a      = c(0, 0.2, 0.3, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75),
#'   age_prop       = c(0.2, 0.8),
#'   contact_matrix = matrix(c(22, 16, 28, 120), nrow = 2, byrow = TRUE),
#'   sim_num        = 100, seed = 42
#' )
#' plot_estimates(result)
#' }
ImmuPop_est_baseline <- function(df_baseline, protect_c, protect_a, age_prop, contact_matrix, sim_num = 500, seed = NULL, child_groups = 1L) {
  if (!is.null(seed)) set.seed(seed)

  if (!is.data.frame(df_baseline))
    stop("'df_baseline' must be a data frame, as returned by generate_data().",
         call. = FALSE)
  if (!"epi" %in% names(df_baseline))
    stop("'df_baseline' is missing the 'epi' column. Did you run generate_data() first?",
         call. = FALSE)
  if (nrow(df_baseline) == 0)
    stop(paste0("'df_baseline' has 0 rows. Did you filter on a 'baseline' value that ",
                "does not occur? The column is usually coded \"yes\"/\"no\"."),
         call. = FALSE)
  n_na_epi <- sum(is.na(df_baseline$epi))
  if (n_na_epi > 0) {
    warning(sprintf("%d row(s) have 'epi' = NA and were excluded.", n_na_epi),
            call. = FALSE)
    df_baseline <- df_baseline[!is.na(df_baseline$epi), , drop = FALSE]
    if (nrow(df_baseline) == 0)
      stop("No rows remain after excluding those with 'epi' = NA.", call. = FALSE)
  }

  # Split dataframe by epidemic group (`epi`).
  # drop = TRUE: a factor `epi` carrying an unused level (common after
  # subsetting) would otherwise yield a 0-row group and fail with the
  # unhelpful "'df' has 0 rows" from the per-time-point validator. The emptiness
  # checks above keep this from collapsing epi_list to list(), which would reach
  # dplyr::arrange() with a 0x0 frame and fail on a missing 'estimator' column.
  epi_list <- split(df_baseline, df_baseline$epi, drop = TRUE)

  # Loop through each epidemic group to estimate immunity
  result_all <- lapply(epi_list, function(df) {
    myepi <- unique(df$epi)

    # Estimate immunity for each epidemic
    estimate_res <- ImmuPop_est_timepoint(df,
      protect_c = protect_c, protect_a = protect_a, age_prop = age_prop,
      contact_matrix = contact_matrix, sim_num = sim_num,
      child_groups = child_groups
    )

    # Organize and reshape results into a dataframe
    result_epi <- estimate_res %>%
      mutate(epi = myepi) %>%
      dplyr::arrange(estimator) %>%
      dplyr::select(estimator, epi, value, CI_lwr, CI_upr)

    return(result_epi)
  })

  # Combine results from all epidemics
  result <- bind_rows(result_all) %>%
    dplyr::arrange(estimator, epi)

  .new_ImmuPop_result(result, type = "baseline")
}
