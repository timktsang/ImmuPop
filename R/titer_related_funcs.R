#' Calculate the geometric mean of titer values
#'
#' This function calculates the geometric mean for raw titer values.
#'
#' @param raw_titer A numeric vector of raw titer values
#' @return The geometric mean of the titer values
#' @export
geo_mean <- function(raw_titer) {
  return(exp(mean(log(raw_titer), na.rm = TRUE)))
}


#' Calculate the weighted geometric mean for the population
#'
#' This function calculates the weighted geometric mean across different age groups.
#'
#' @param resampled_df A dataframe containing raw titer values and age group information
#' @param age_prop A vector of age group proportions
#' @return The weighted geometric mean for the population
#' @export
weighted_gmt <- function(resampled_df, age_prop) {
  # sort() so that age groups line up with age_prop by age-group order, not by
  # order of appearance in the data frame.
  if (!all(c("raw_titer", "agegp1") %in% names(resampled_df)))
    stop("'resampled_df' must have columns: raw_titer, agegp1. ",
         "Use the output of generate_data().", call. = FALSE)
  # Same reason as in validate_estimation_inputs(): sort() on a character vector
  # is lexicographic, so "[18,50)" would come before "[5,18)" and age_prop would
  # be applied to the wrong groups, silently.
  if (!is.factor(resampled_df$agegp1))
    stop(paste0("'agegp1' must be a factor whose level order follows the age ",
                "breakpoints, as returned by generate_data(). A character column is ",
                "sorted lexicographically (e.g. '[18,50)' before '[5,18)'), which ",
                "would pair 'age_prop' with the wrong age groups."),
         call. = FALSE)
  if (any(is.na(resampled_df$agegp1)))
    stop(sprintf(paste0("%d row(s) have 'agegp1' = NA. Subsetting with agegp1 == <group> ",
                        "would inject NA into every age group's titers."),
                 sum(is.na(resampled_df$agegp1))), call. = FALSE)
  # levels(), not sort(unique()): an age-group level with no observations would
  # otherwise vanish from the count and let a too-short age_prop through, with
  # every weight then applied one group too early.
  age_groups <- levels(resampled_df$agegp1)
  empty_levels <- names(which(table(resampled_df$agegp1) == 0))
  if (length(empty_levels) > 0) {
    stop(sprintf(paste0("Age group(s) %s have no observations. Age groups are matched ",
                        "to 'age_prop' by position, so an empty group cannot be dropped."),
                 paste(sprintf("'%s'", empty_levels), collapse = ", ")), call. = FALSE)
  }
  if (length(age_groups) != length(age_prop)) {
    stop(sprintf("'resampled_df' has %d age group(s) but 'age_prop' has %d element(s).",
                 length(age_groups), length(age_prop)), call. = FALSE)
  }
  if (!is.numeric(age_prop) || length(dim(age_prop)) > 1L ||
      any(!is.finite(age_prop)) || any(age_prop < 0))
    stop("'age_prop' must be non-negative, finite numeric proportions.", call. = FALSE)
  # Proportions, not counts. age_prop is used as a weight without being
  # normalised here, so counts such as c(20, 40, 40) used to give an infinite GMT.
  # The estimators apply the same 0.01 tolerance, and normalise the slack away.
  if (abs(sum(age_prop) - 1) > 0.01)
    stop(sprintf("'age_prop' must sum to approximately 1, got %.4f.", sum(age_prop)),
         call. = FALSE)
  age_prop <- as.numeric(age_prop) / sum(age_prop)

  geo_means <- sapply(age_groups, function(agegp) {
    agegp_resampled_titer <- resampled_df$raw_titer[resampled_df$agegp1 == agegp]
    geo_mean(agegp_resampled_titer)
  })

  weighted_gmt_value <- exp(sum(age_prop * log(geo_means)))
  return(weighted_gmt_value)
}

#' Calculate the weighted proportion of seropositive individuals
#'
#' This function calculates the weighted proportion of individuals with
#' detectable antibody (raw_titer >= 10, i.e., HAI titer >= 1:10).
#'
#' @param resampled_df A dataframe containing raw titer values and age group information
#' @param age_prop A vector of age group proportions
#' @return The weighted proportion of seropositive individuals for the population
#' @export
weighted_prop_HImorethan5 <- function(resampled_df, age_prop) {
  # sort() so that age groups line up with age_prop by age-group order, not by
  # order of appearance in the data frame.
  if (!all(c("raw_titer", "agegp1") %in% names(resampled_df)))
    stop("'resampled_df' must have columns: raw_titer, agegp1. ",
         "Use the output of generate_data().", call. = FALSE)
  # Same reason as in validate_estimation_inputs(): sort() on a character vector
  # is lexicographic, so "[18,50)" would come before "[5,18)" and age_prop would
  # be applied to the wrong groups, silently.
  if (!is.factor(resampled_df$agegp1))
    stop(paste0("'agegp1' must be a factor whose level order follows the age ",
                "breakpoints, as returned by generate_data(). A character column is ",
                "sorted lexicographically (e.g. '[18,50)' before '[5,18)'), which ",
                "would pair 'age_prop' with the wrong age groups."),
         call. = FALSE)
  if (any(is.na(resampled_df$agegp1)))
    stop(sprintf(paste0("%d row(s) have 'agegp1' = NA. Subsetting with agegp1 == <group> ",
                        "would inject NA into every age group's titers."),
                 sum(is.na(resampled_df$agegp1))), call. = FALSE)
  # levels(), not sort(unique()): an age-group level with no observations would
  # otherwise vanish from the count and let a too-short age_prop through, with
  # every weight then applied one group too early.
  age_groups <- levels(resampled_df$agegp1)
  empty_levels <- names(which(table(resampled_df$agegp1) == 0))
  if (length(empty_levels) > 0) {
    stop(sprintf(paste0("Age group(s) %s have no observations. Age groups are matched ",
                        "to 'age_prop' by position, so an empty group cannot be dropped."),
                 paste(sprintf("'%s'", empty_levels), collapse = ", ")), call. = FALSE)
  }
  if (length(age_groups) != length(age_prop)) {
    stop(sprintf("'resampled_df' has %d age group(s) but 'age_prop' has %d element(s).",
                 length(age_groups), length(age_prop)), call. = FALSE)
  }
  if (!is.numeric(age_prop) || length(dim(age_prop)) > 1L ||
      any(!is.finite(age_prop)) || any(age_prop < 0))
    stop("'age_prop' must be non-negative, finite numeric proportions.", call. = FALSE)
  # Proportions, not counts. age_prop is used as a weight without being
  # normalised here, so counts such as c(20, 40, 40) used to give a proportion above 1.
  # The estimators apply the same 0.01 tolerance, and normalise the slack away.
  if (abs(sum(age_prop) - 1) > 0.01)
    stop(sprintf("'age_prop' must sum to approximately 1, got %.4f.", sum(age_prop)),
         call. = FALSE)
  age_prop <- as.numeric(age_prop) / sum(age_prop)

  prop_eachage <- sapply(age_groups, function(agegp) {
    agegp_resampled_titer <- resampled_df$raw_titer[resampled_df$agegp1 == agegp]
    prop_morethan5 <- sum(agegp_resampled_titer >= 10) / length(agegp_resampled_titer)
    return(prop_morethan5)
  })

  weighted_prop_value <- sum(prop_eachage * age_prop)
  return(weighted_prop_value)
}
