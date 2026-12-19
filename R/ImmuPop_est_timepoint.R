#' Estimate population immunity at a single time point
#'
#' Estimates population immunity, the relative reduction in transmissibility (R0),
#' the geometric mean titer (GMT), and the proportion of individuals with
#' detectable antibody (raw_titer >= 10) for a single time point. Uses bootstrap
#' resampling and MCMC-based Dirichlet estimation with age-specific protection
#' curves.
#'
#' This is the core estimation function. For multiple time points use
#' \code{\link{ImmuPop_est_timeseries}}; for pre-epidemic baseline comparison
#' across epidemics use \code{\link{ImmuPop_est_baseline}}.
#'
#' @param df Data frame containing individual data, including age group and raw titer values.
#'   Must have been processed by \code{\link{generate_data}} first (requires \code{agegp1},
#'   \code{raw_titer}, and \code{titer_level} columns).
#' @param protect_c Numeric vector of protection effect for children (one value per titer level).
#' @param protect_a Numeric vector of protection effect for adults (one value per titer level).
#' @param age_prop Numeric vector representing age group proportions in the population (must sum to 1).
#' @param contact_matrix Numeric square matrix of contact frequencies between age groups.
#'   Dimensions must match the length of \code{age_prop}.
#' @param sim_num Number of bootstrap simulations (default = 500).
#' @param seed Optional integer seed for reproducibility (default = NULL).
#' @param child_groups Integer vector of age-group positions that receive
#'   \code{protect_c}; every other group receives \code{protect_a}. Age groups
#'   are numbered in the order of the levels of \code{df$agegp1}, i.e. the order
#'   of \code{cut_age}. Defaults to \code{1L}, the youngest group, which is what
#'   earlier versions assumed. Set it explicitly when \code{cut_age} splits
#'   children across more than one group, e.g. \code{child_groups = 1:2} for
#'   \code{cut_age = c(0, 5, 18, 65, 100)}.
#' @return A data frame with four rows (one per estimator): \code{pop_immun},
#'   \code{RR_R0}, \code{GMT}, \code{prop_5}. Columns: \code{estimator},
#'   \code{value} (median), \code{CI_lwr} (2.5th percentile),
#'   \code{CI_upr} (97.5th percentile).
#' @export
#' @examples
#' data("ImmuPop_raw_data")
#' data_example <- generate_data(ImmuPop_raw_data, cut_age = c(0, 18, 50, 100))
#'
#' # Define age group proportions
#' age_prop <- c(0.2, 0.4, 0.4)
#'
#' # Define contact matrix
#' contact_matrix <- matrix(c(22, 16, 15, 24, 28, 30, 18, 32, 35), nrow = 3, byrow = TRUE)
#'
#' # Define protection effects for children and adults
#' protect_c <- c(0, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95)
#' protect_a <- c(0, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95)
#'
#' # Data at a specific time point (e.g., time == 15).
#' # Note: ImmuPop_raw_data is a small illustrative fixture -- every time point
#' # holds only a handful of subjects, and at time == 15 each of the three age
#' # groups holds exactly one. The bootstrap then has nothing to vary, so the
#' # confidence intervals for GMT and prop_5 come out zero-width. Real analyses
#' # need many subjects per age group per time point.
#' data_example_t <- data_example[data_example$time == 15, ]
#'
#' # Run the estimation function
#' result <- ImmuPop_est_timepoint(
#'   df = data_example_t,
#'   protect_c = protect_c,
#'   protect_a = protect_a,
#'   age_prop = age_prop,
#'   contact_matrix = contact_matrix,
#'   sim_num = 100,
#'   seed = 42
#' )
#'
#' print(result)
ImmuPop_est_timepoint <- function(df, protect_c, protect_a, age_prop, contact_matrix, sim_num = 500, seed = NULL, child_groups = 1L) {
  if (!is.null(seed)) set.seed(seed)

  # Input validation
  validate_estimation_inputs(df, protect_c, protect_a, age_prop, contact_matrix, sim_num)

  # age_prop only has to sum to 1 within 0.01, so normalise it exactly before
  # use. weighted_gmt() raises the titers to sum(age_prop), where a 1% slack is
  # a ~7% error at the top of the dilution series, and a sum above 1 lets
  # pop_immun and prop_5 exceed 1. as.numeric() also drops the dim and names
  # that a 1-D table carries into the %*% below.
  age_prop <- as.numeric(age_prop)
  age_prop <- age_prop / sum(age_prop)

  # Perform bootstrap sampling and calculate weighted GMT and proportion seropositive
  bootstrap_res <- replicate(sim_num, {
    resampled_list <- sapply(sort(unique(df$agegp1)), function(myagegp) {
      agegp1_titer <- df$raw_titer[df$agegp1 == myagegp]
      # Index, never sample() the values directly: sample(x, ...) treats a
      # length-1 numeric x >= 1 as 1:x, so an age group with a single subject
      # would resample uniformly from 1..raw_titer instead of returning it.
      agegp1_titer[sample.int(length(agegp1_titer), replace = TRUE)]
    }, simplify = FALSE)

    # Reshape the sampled data back into a data frame
    resampled_df <- data.frame(raw_titer = unlist(resampled_list),
                               agegp1 = rep(sort(unique(df$agegp1)), as.numeric(table(df$agegp1))))

    gmt_value <- weighted_gmt(resampled_df, age_prop)
    prop_morethan5_value <- weighted_prop_HImorethan5(resampled_df, age_prop)

    c(gmt_value, prop_morethan5_value)
  }) %>%
    t() %>%
    as.data.frame()

  colnames(bootstrap_res) <- c("GMT", "Prop_5")

  # Calculate confidence intervals (95%) for GMT and proportion seropositive
  gmt_ci <- quantile(bootstrap_res$GMT, c(0.025, 0.5, 0.975))
  prop5_ci <- quantile(bootstrap_res$Prop_5, c(0.025, 0.5, 0.975))

  # Protection effects
  # Which age groups get protect_c. The default, group 1, is what every earlier
  # version hard-coded; name more when cut_age splits children into several
  # groups, e.g. child_groups = 1:2 for cut_age = c(0, 5, 18, 65, 100).
  if (!is.numeric(child_groups) || length(child_groups) == 0 ||
      any(!is.finite(child_groups)) || any(child_groups != round(child_groups)))
    stop("'child_groups' must be a non-empty vector of whole-number age-group indices.",
         call. = FALSE)
  child_groups <- as.integer(child_groups)
  if (any(child_groups < 1) || any(child_groups > length(age_prop)))
    stop(sprintf(paste0("'child_groups' must index the age groups, i.e. be between 1 and ",
                        "%d (the length of 'age_prop'); got %s."),
                 length(age_prop), paste(sort(unique(child_groups)), collapse = ", ")),
         call. = FALSE)

  z1 <- protect_c
  z2 <- protect_a
  k <- seq_len(length(z1))

  agegp_num <- length(age_prop)

  imp_my_virus <- matrix(NA, ncol = agegp_num, nrow = sim_num)
  table_matrix <- table(df$agegp1, df$titer_level) %>% as.matrix()
  myvirus_age_titer_Freq <- fill_matrix(table_matrix, n_row = agegp_num, n_col = length(z1))

  # MCMC-based immune proportion estimation.
  # One rdirichlet() call per age group draws all sim_num posterior samples at
  # once; the previous nested loop re-drew a whole sim_num x k matrix for every
  # (i, j) and kept only row i, which is statistically identical but O(sim_num^2).
  for (j in 1:agegp_num) {
    z <- if (j %in% child_groups) z1 else z2
    my_virus_freq_age_j <- rdirichlet(sim_num, myvirus_age_titer_Freq[j, ] + 0.01)
    imp_my_virus[, j] <- drop(my_virus_freq_age_j[, k, drop = FALSE] %*% z[k])
  }

  # Compute population immunity and R0 reduction.
  # %*% matches each age-group column to its own weight; `imp * age_prop` would
  # recycle age_prop down the rows instead, mismatching weights to age groups.
  imp_my_virus_pop <- drop(imp_my_virus %*% age_prop)
  sus_my_virus <- 1 - imp_my_virus

  # Re(): an asymmetric contact matrix can have a complex conjugate pair of
  # subdominant eigenvalues, and max() rejects a complex vector.
  r0 <- max(Re(eigen(contact_matrix)$values))
  my_virus_re <- apply(sus_my_virus, 1, function(x) max(Re(eigen(x * contact_matrix)$values)))
  my_virus_reduct_trans <- 1 - my_virus_re / r0

  # Store results
  my_virus_results <- data.frame(
    "pop_immun" = imp_my_virus_pop,
    "RR_R0" = my_virus_reduct_trans
  )

  # Compute confidence intervals for population immunity and R0 reduction
  pop_immune_prop <- quantile(my_virus_results$pop_immun, c(0.5, 0.025, 0.975))
  RR_R0 <- quantile(my_virus_results$RR_R0, c(0.5, 0.025, 0.975))

  # Create final result data frame
  estimate_res <- data.frame(
    estimator = c("pop_immun", "RR_R0", "GMT", "prop_5"),
    value = c(pop_immune_prop[1], RR_R0[1], gmt_ci[2], prop5_ci[2]),
    CI_lwr = c(pop_immune_prop[2], RR_R0[2], gmt_ci[1], prop5_ci[1]),
    CI_upr = c(pop_immune_prop[3], RR_R0[3], gmt_ci[3], prop5_ci[3])
  )

  .new_ImmuPop_result(estimate_res, type = "timepoint")
}
