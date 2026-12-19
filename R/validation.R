#' Validate inputs for estimation functions
#'
#' Internal function that checks all inputs before running estimation.
#' Called at the start of \code{\link{ImmuPop_est_timepoint}}.
#'
#' @param df Data frame with individual data.
#' @param protect_c Numeric vector of protection effects for children.
#' @param protect_a Numeric vector of protection effects for adults.
#' @param age_prop Numeric vector of age group proportions.
#' @param contact_matrix Numeric contact matrix.
#' @param sim_num Number of simulations.
#' @return Invisible TRUE if all checks pass.
#' @keywords internal
validate_estimation_inputs <- function(df, protect_c, protect_a, age_prop, contact_matrix, sim_num) {
  # df must be a data frame
  if (!is.data.frame(df))
    stop("'df' must be a data frame.", call. = FALSE)

  # df must not be empty
  if (nrow(df) == 0)
    stop("'df' has 0 rows. Did you filter to a time point with no data?", call. = FALSE)

  # Required columns (from generate_data output)
  required_cols <- c("agegp1", "raw_titer", "titer_level")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0)
    stop(sprintf("'df' is missing required columns: %s. Did you run generate_data() first?",
                 paste(missing_cols, collapse = ", ")), call. = FALSE)

  # age_prop must be numeric, finite, non-negative and sum to ~1
  # is.numeric() is TRUE for a matrix, which would survive every check here and
  # then fail at `imp_my_virus %*% age_prop` with "non-conformable arguments".
  # length(dim(x)) > 1L, not !is.null(dim(x)): prop.table(table(df$agegp1)) is a
  # 1-D table whose dim has length 1. It is conformable with %*% and is a normal
  # way to build age_prop, so only 2-D and higher matrices/arrays are refused.
  if (!is.numeric(age_prop) || length(age_prop) == 0 || length(dim(age_prop)) > 1L)
    stop("'age_prop' must be a non-empty numeric vector (not a matrix or array).",
         call. = FALSE)
  if (any(!is.finite(age_prop)))
    stop("'age_prop' must not contain NA, NaN or Inf.", call. = FALSE)
  if (any(age_prop < 0))
    stop("'age_prop' must not contain negative proportions.", call. = FALSE)
  if (abs(sum(age_prop) - 1) > 0.01)
    stop(sprintf("'age_prop' must sum to approximately 1, got %.4f.", sum(age_prop)),
         call. = FALSE)

  # contact_matrix must be square with dimension matching age_prop
  if (!is.matrix(contact_matrix))
    stop("'contact_matrix' must be a matrix.", call. = FALSE)
  if (nrow(contact_matrix) != ncol(contact_matrix))
    stop("'contact_matrix' must be square.", call. = FALSE)
  if (nrow(contact_matrix) != length(age_prop))
    stop(sprintf("'contact_matrix' dimension (%d) must match length of 'age_prop' (%d).",
                 nrow(contact_matrix), length(age_prop)), call. = FALSE)
  if (!is.numeric(contact_matrix))
    stop("'contact_matrix' must be numeric.", call. = FALSE)
  if (any(!is.finite(contact_matrix)))
    stop("'contact_matrix' must not contain NA, NaN or Inf.", call. = FALSE)
  if (any(contact_matrix < 0))
    stop("'contact_matrix' must not contain negative contact rates.", call. = FALSE)
  # r0 is the dominant eigenvalue and divides the R0 reduction, so it must be > 0
  if (max(Re(eigen(contact_matrix)$values)) <= 0)
    stop("'contact_matrix' must have a positive dominant eigenvalue (R0); an all-zero matrix gives none.",
         call. = FALSE)

  # protect_c and protect_a must be numeric probabilities, same length
  if (!is.numeric(protect_c) || length(protect_c) == 0)
    stop("'protect_c' must be a non-empty numeric vector.", call. = FALSE)
  if (!is.numeric(protect_a) || length(protect_a) == 0)
    stop("'protect_a' must be a non-empty numeric vector.", call. = FALSE)
  if (length(protect_c) != length(protect_a))
    stop("'protect_c' and 'protect_a' must have the same length.", call. = FALSE)
  if (any(!is.finite(protect_c)) || any(!is.finite(protect_a)))
    stop("'protect_c' and 'protect_a' must not contain NA, NaN or Inf.", call. = FALSE)
  if (any(protect_c < 0 | protect_c > 1) || any(protect_a < 0 | protect_a > 1))
    stop("'protect_c' and 'protect_a' must be probabilities between 0 and 1.", call. = FALSE)

  # sim_num must be a single positive whole number
  if (!is.numeric(sim_num) || length(sim_num) != 1 || !is.finite(sim_num) ||
      sim_num < 1 || sim_num != round(sim_num))
    stop("'sim_num' must be a positive integer.", call. = FALSE)

  # agegp1 must be a factor. Age groups are ordered with sort(), and for a
  # character vector that is LEXICOGRAPHIC: "[18,50)" sorts before "[5,18)" and
  # "adult" before "child". The order decides which group gets age_prop[1],
  # row/column 1 of contact_matrix and protect_c, so a character column would
  # silently hand the children's weight and protection curve to an adult group.
  # generate_data() returns a factor whose levels follow cut_age.
  if (!is.factor(df$agegp1))
    stop(paste0("'agegp1' must be a factor whose level order follows the age ",
                "breakpoints, as returned by generate_data(). A character column ",
                "is sorted lexicographically (e.g. '[18,50)' before '[5,18)'), ",
                "which would map age groups to 'age_prop', 'contact_matrix' and ",
                "the children/adult protection split in the wrong order. ",
                "Re-run generate_data(), or supply factor(agegp1, levels = <age order>)."),
         call. = FALSE)

  # Age outside the range of cut_age produces agegp1 = NA. unique() counts NA as
  # a group but table() does not, so the two fall out of step further down and
  # the resulting error says nothing about the real cause.
  n_na_agegp <- sum(is.na(df$agegp1))
  if (n_na_agegp > 0)
    stop(sprintf(paste0("%d row(s) have 'agegp1' = NA, i.e. an age outside the range of ",
                        "'cut_age'. Widen 'cut_age' to cover every age, or drop those rows."),
                 n_na_agegp), call. = FALSE)

  # An age-group level with no observations is ambiguous and must not be
  # silently dropped: the estimator treats the FIRST age group as children
  # (protect_c) purely by position, so removing an empty level would shift every
  # later group up one and apply the children's protection and population weight
  # to an adult group. Refuse, and name the level, so the caller decides.
  empty_levels <- names(which(table(df$agegp1) == 0))
  if (length(empty_levels) > 0)
      stop(sprintf(paste0("Age group(s) %s have no observations in this data. ",
                          "Age groups are matched to 'age_prop', 'contact_matrix' and the ",
                          "children/adult protection split by position, so an empty group ",
                          "cannot be dropped automatically. Either use a 'cut_age' that every ",
                          "group is represented in, or subset to time points that contain all ",
                          "age groups."),
                   paste(sprintf("'%s'", empty_levels), collapse = ", ")), call. = FALSE)

  # Number of age groups in data must match age_prop
  n_agegp_data <- length(unique(df$agegp1))
  if (n_agegp_data != length(age_prop))
    stop(sprintf("Data has %d age group(s) but 'age_prop' has %d elements. Ensure all age groups are present in the data slice.",
                 n_agegp_data, length(age_prop)), call. = FALSE)

  # raw_titer feeds geo_mean() (via log) and the seropositive proportion, neither
  # of which guards against NA or non-positive values. titer_level being valid
  # does not imply raw_titer is, because the two can be edited independently.
  if (!is.numeric(df$raw_titer))
    stop("'raw_titer' must be numeric.", call. = FALSE)
  if (any(!is.finite(df$raw_titer)))
    stop(sprintf("%d row(s) have a 'raw_titer' that is NA, NaN or Inf.",
                 sum(!is.finite(df$raw_titer))), call. = FALSE)
  if (any(df$raw_titer <= 0))
    stop(sprintf(paste0("%d row(s) have a 'raw_titer' <= 0. Titers are log-transformed, ",
                        "so undetectable titers must be coded as 5, not 0."),
                 sum(df$raw_titer <= 0)), call. = FALSE)

  # titer_level must be positive whole numbers. generate_data() computes
  # log2(raw_titer / 5) + 1, so anything else means raw_titer is off the
  # doubling-dilution scale (e.g. 0, 2.5, 30). Such values cannot be matched to
  # a protection level and would otherwise be dropped or mis-assigned silently.
  titer_level <- df$titer_level
  if (!is.numeric(titer_level))
    stop("'titer_level' must be numeric. Did you run generate_data() first?", call. = FALSE)
  bad_level <- !is.finite(titer_level) | titer_level < 1 |
    titer_level != round(titer_level)
  if (any(bad_level)) {
    bad_titer <- if ("raw_titer" %in% names(df)) unique(df$raw_titer[bad_level]) else numeric(0)
    stop(sprintf(
      paste0("%d row(s) have a 'titer_level' that is not a positive whole number%s. ",
             "'raw_titer' must be on the HAI doubling-dilution scale (5, 10, 20, 40, ...), ",
             "with undetectable titers coded as 5."),
      sum(bad_level),
      if (length(bad_titer) > 0)
        sprintf(" (from raw_titer %s)",
                paste(sort(bad_titer)[seq_len(min(5L, length(bad_titer)))], collapse = ", "))
      else ""), call. = FALSE)
  }

  # Every observed titer level needs a protection value. Levels above
  # length(protect_c) have no z value and would be dropped from the Dirichlet,
  # removing the most-protected individuals from the population.
  max_level <- max(titer_level)
  if (max_level > length(protect_c))
    stop(sprintf(
      paste0("Data contains titer level %d (raw_titer %g) but 'protect_c'/'protect_a' ",
             "only define %d level(s). Supply one protection value per titer level, ",
             "from level 1 (raw_titer 5) up to level %d."),
      max_level, 5 * 2^(max_level - 1), length(protect_c), max_level), call. = FALSE)

  invisible(TRUE)
}
