# Regression tests for the age-group / titer-level weighting bugs:
#   1. rowSums(imp_my_virus * age_prop) recycled age_prop down the rows
#   2. fill_matrix() dropped unmatched column names and then copied the rest BY
#      POSITION, shifting every column that followed an unmatched name
#   3. weighted_gmt() / weighted_prop_HImorethan5() used unique() not sort(unique())
#   4. an empty age-group factor level was accepted and shifted the
#      children/adult protection split onto the wrong age group
#   5. sample() resampled 1:raw_titer for an age group of one subject
#   6. a character agegp1 ordered age groups lexicographically
#
# Most of these fail on the pre-fix code. Those that do not -- the fill_matrix
# alignment test in Block 2, "validation accepts a full-length protection
# vector" in Block 5, and the whole of Block 7 (protect_c vs protect_a, which
# was never broken) -- are kept as guards against future regressions rather
# than as proof of a past bug.

## 1. Population immunity must be a true weighted average -----------------------

test_that("pop_immun is weighted by age group, not by simulation row", {
  skip_if_not_installed("MCMCpack")

  # Three age groups with deliberately very different titer distributions:
  # group 1 all at the top titer, group 3 all undetectable. A weighted average
  # must therefore move when age_prop moves.
  mk <- function() {
    df <- rbind(
      data.frame(age = rep(10, 40), raw_titer = rep(1280, 40)),
      data.frame(age = rep(30, 40), raw_titer = rep(40, 40)),
      data.frame(age = rep(70, 40), raw_titer = rep(5, 40))
    )
    generate_data(df, cut_age = c(0, 18, 50, 100))
  }
  protect <- c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.9)

  run <- function(age_prop) {
    res <- ImmuPop_est_timepoint(
      df = mk(), protect_c = protect, protect_a = protect,
      age_prop = age_prop,
      contact_matrix = matrix(10, nrow = 3, ncol = 3),
      sim_num = 200, seed = 1
    )
    res$value[res$estimator == "pop_immun"]
  }

  # Per-group immunity is ~0.9 / ~0.3 / ~0 (protect[9] / protect[4] / protect[1]).
  heavy_young <- run(c(0.90, 0.05, 0.05))
  heavy_old   <- run(c(0.05, 0.05, 0.90))

  # Weighting the high-titer group heavily must give much higher immunity.
  expect_gt(heavy_young, 0.7)
  expect_lt(heavy_old, 0.1)
  expect_gt(heavy_young - heavy_old, 0.5)
})

test_that("pop_immun equals the analytic weighted mean when all groups are identical", {
  skip_if_not_installed("MCMCpack")

  # Every age group has the same titer, so immunity is the same in each group
  # and the weighted mean must equal that common value for ANY age_prop.
  # Under the recycling bug the answer drifts with the weights.
  df <- rbind(
    data.frame(age = rep(10, 60), raw_titer = rep(80, 60)),
    data.frame(age = rep(30, 60), raw_titer = rep(80, 60)),
    data.frame(age = rep(70, 60), raw_titer = rep(80, 60)),
    data.frame(age = rep(80, 60), raw_titer = rep(80, 60))
  )
  df <- generate_data(df, cut_age = c(0, 18, 50, 75, 100))
  protect <- c(0, 0, 0, 0, 0.6, 0, 0, 0, 0)   # only level 5 (titer 80) protects

  # sim_num divisible by the number of age groups: the worst case for the old
  # recycling bug, where every column in a row got the SAME weight, so each row
  # became age_prop[k] * sum(row) instead of a weighted mean.
  #
  # age_prop must be ASYMMETRIC here. With weights symmetric about 1/n (e.g.
  # c(0.1, 0.2, 0.3, 0.4)) the buggy values are {0.24, 0.48, 0.72, 0.96} in
  # equal numbers and their median is exactly 0.6 too, so the test would pass
  # on the broken code by arithmetic coincidence. With c(0.7, 0.1, 0.1, 0.1)
  # the buggy median is 0.24 against a correct 0.6.
  res <- ImmuPop_est_timepoint(
    df = df, protect_c = protect, protect_a = protect,
    age_prop = c(0.7, 0.1, 0.1, 0.1),
    contact_matrix = matrix(10, nrow = 4, ncol = 4),
    sim_num = 200, seed = 7
  )
  pop_immun <- res$value[res$estimator == "pop_immun"]

  # All groups sit at ~0.6, so the weighted mean is ~0.6 regardless of weights.
  expect_equal(pop_immun, 0.6, tolerance = 0.02)
})

## 2. fill_matrix must never silently drop or shift a column --------------------

test_that("fill_matrix keeps columns aligned when a titer level is missing", {
  # Guard, not a regression proof: the pre-fix code also handled this case
  # correctly, because position and name only diverge once a column name fails
  # to match (see the next test).
  #
  # Levels 1, 2 and 4 observed; level 3 absent. Each count must land in the
  # column named after its own level, and level 3 must stay zero.
  orig <- matrix(c(7, 70, 8, 80, 9, 90), nrow = 2,
                 dimnames = list(NULL, c("1", "2", "4")))

  result <- fill_matrix(orig, n_row = 2, n_col = 5)

  expect_equal(result[, "1"], c(7, 70), ignore_attr = TRUE)
  expect_equal(result[, "2"], c(8, 80), ignore_attr = TRUE)
  expect_equal(result[, "3"], c(0, 0), ignore_attr = TRUE)
  expect_equal(result[, "4"], c(9, 90), ignore_attr = TRUE)
  expect_equal(result[, "5"], c(0, 0), ignore_attr = TRUE)
  # No individual may be created or lost.
  expect_equal(rowSums(result), rowSums(orig), ignore_attr = TRUE)
})

test_that("fill_matrix errors instead of dropping an unmatched column", {
  # Level 0 comes from raw_titer < 5 (e.g. undetectable coded as 2.5). This is
  # the shape that made the pre-fix code shift: after dropping the NA for "0"
  # it wrote the level-0 count into level 1 and the level-1 count into level 2,
  # and lost level 2 entirely.
  orig_low <- matrix(c(1, 2, 3), nrow = 1,
                     dimnames = list(NULL, c("0", "1", "2")))
  expect_error(fill_matrix(orig_low, n_row = 1, n_col = 5), "Cannot place column")

  # Non-integer level comes from a non-doubling raw_titer (e.g. 30).
  orig_frac <- matrix(c(1, 2), nrow = 1,
                      dimnames = list(NULL, c("1", "3.58496250072116")))
  expect_error(fill_matrix(orig_frac, n_row = 1, n_col = 5), "Cannot place column")

  # Level above the number of protection values must not vanish.
  orig_high <- matrix(c(1, 2), nrow = 1, dimnames = list(NULL, c("1", "11")))
  expect_error(fill_matrix(orig_high, n_row = 1, n_col = 10), "Cannot place column")
})

test_that("fill_matrix requires column names", {
  expect_error(fill_matrix(matrix(1:4, nrow = 2), n_row = 2, n_col = 4),
               "must have column names")
})

## 3. Weighted helpers must order age groups, not take them as they come --------

test_that("weighted_gmt orders age groups before applying age_prop", {
  # Rows deliberately start with the OLDER group, so order of appearance and
  # age-group order disagree.
  df <- data.frame(
    raw_titer = c(160, 160, 10, 10),
    agegp1 = factor(c("[18,100)", "[18,100)", "[0,18)", "[0,18)"),
                   levels = c("[0,18)", "[18,100)"))
  )
  # age_prop refers to [0,18) = 0.2 and [18,100) = 0.8.
  expect_equal(weighted_gmt(df, c(0.2, 0.8)),
               exp(0.2 * log(10) + 0.8 * log(160)), tolerance = 1e-8)
})

test_that("weighted_prop_HImorethan5 orders age groups before applying age_prop", {
  df <- data.frame(
    raw_titer = c(40, 40, 5, 5),
    agegp1 = factor(c("[18,100)", "[18,100)", "[0,18)", "[0,18)"),
                   levels = c("[0,18)", "[18,100)"))
  )
  # [0,18) is 0% seropositive, [18,100) is 100%; weights 0.2 / 0.8 -> 0.8.
  expect_equal(weighted_prop_HImorethan5(df, c(0.2, 0.8)), 0.8)
})

test_that("weighted helpers reject an age_prop of the wrong length", {
  df <- data.frame(raw_titer = c(10, 20), agegp1 = factor(c("a", "b")))
  expect_error(weighted_gmt(df, c(1)), "age_prop")
  expect_error(weighted_prop_HImorethan5(df, c(1)), "age_prop")
})

## 4. Empty age-group levels ----------------------------------------------------

test_that("an empty age group is refused, not silently dropped", {
  skip_if_not_installed("MCMCpack")

  # cut_age creates three levels but this slice has nobody in [0,18).
  df <- generate_data(
    data.frame(age = c(30, 32, 35, 70, 72, 75),
               raw_titer = c(1280, 1280, 1280, 5, 5, 5)),
    cut_age = c(0, 18, 50, 100)
  )
  expect_equal(nlevels(df$agegp1), 3L)
  expect_equal(length(unique(df$agegp1)), 2L)

  # Age groups map to age_prop, contact_matrix and the children/adult split BY
  # POSITION, so dropping the empty [0,18) would promote [18,50) to "children"
  # and hand it protect_c plus the children's population weight. Passing a
  # length-2 age_prop must therefore be refused, naming the empty group.
  expect_error(
    ImmuPop_est_timepoint(
      df = df,
      protect_c = c(0, 0, 0, 0, 0, 0, 0, 0, 1),   # children protected at 1:1280
      protect_a = rep(0, 9),                      # adults never protected
      age_prop = c(0.5, 0.5),
      contact_matrix = matrix(10, nrow = 2, ncol = 2),
      sim_num = 50, seed = 42
    ),
    "no observations"
  )

  # The length-3 age_prop is refused too, as it always was.
  expect_error(
    ImmuPop_est_timepoint(
      df = df,
      protect_c = rep(0.5, 9), protect_a = rep(0.5, 9),
      age_prop = c(0.3, 0.3, 0.4),
      contact_matrix = matrix(10, nrow = 3, ncol = 3),
      sim_num = 50, seed = 42
    ),
    "no observations"
  )

  # Dropping the level deliberately is the caller's call, and then it works.
  df_dropped <- df
  df_dropped$agegp1 <- droplevels(df_dropped$agegp1)
  result <- ImmuPop_est_timepoint(
    df = df_dropped,
    protect_c = rep(0, 9), protect_a = rep(0, 9),
    age_prop = c(0.5, 0.5),
    contact_matrix = matrix(10, nrow = 2, ncol = 2),
    sim_num = 50, seed = 42
  )
  expect_equal(nrow(result), 4)
  expect_true(all(is.finite(result$value)))
})

test_that("an age outside cut_age is reported as such", {
  df <- generate_data(data.frame(age = c(10, 70, 120), raw_titer = c(10, 20, 40)),
                      cut_age = c(0, 18, 100))
  expect_true(any(is.na(df$agegp1)))
  expect_error(
    validate_estimation_inputs(df, c(0, 0.5, 0.6), c(0, 0.5, 0.6), c(0.2, 0.8),
                               matrix(1, 2, 2), 100),
    "outside the range of 'cut_age'"
  )
})

## 5. Validation of titer levels -------------------------------------------------

test_that("validation rejects titer levels off the doubling-dilution scale", {
  # raw_titer 2.5 -> titer_level 0
  df_low <- generate_data(data.frame(age = c(10, 70), raw_titer = c(2.5, 10)),
                          cut_age = c(0, 18, 100))
  expect_error(
    validate_estimation_inputs(df_low, c(0, 0.5), c(0, 0.5), c(0.2, 0.8),
                               matrix(1, 2, 2), 100),
    "positive whole number"
  )

  # raw_titer 30 -> non-integer titer_level
  df_frac <- generate_data(data.frame(age = c(10, 70), raw_titer = c(30, 10)),
                           cut_age = c(0, 18, 100))
  expect_error(
    validate_estimation_inputs(df_frac, c(0, 0.5), c(0, 0.5), c(0.2, 0.8),
                               matrix(1, 2, 2), 100),
    "positive whole number"
  )
})

test_that("validation rejects protection vectors shorter than the observed levels", {
  df <- generate_data(data.frame(age = c(10, 70), raw_titer = c(1280, 10)),
                      cut_age = c(0, 18, 100))
  # raw_titer 1280 is titer level 9 but only 5 protection values are given.
  expect_error(
    validate_estimation_inputs(df, rep(0.5, 5), rep(0.5, 5), c(0.2, 0.8),
                               matrix(1, 2, 2), 100),
    "titer level 9.*only define 5"
  )
})

test_that("validation accepts a full-length protection vector", {
  df <- generate_data(data.frame(age = c(10, 70), raw_titer = c(1280, 10)),
                      cut_age = c(0, 18, 100))
  expect_true(
    validate_estimation_inputs(df, rep(0.5, 9), rep(0.5, 9), c(0.2, 0.8),
                               matrix(1, 2, 2), 100)
  )
})

## 6. Bootstrap resampling -------------------------------------------------------

test_that("a single-subject age group resamples its own titer (regression: sample() length-1 trap)", {
  skip_if_not_installed("MCMCpack")

  # sample(x, size = 1, replace = TRUE) treats a length-1 numeric x >= 1 as 1:x,
  # so one subject with raw_titer = 40 used to be resampled uniformly from
  # 1..40. GMT and prop_5 must instead be exactly 40 and 1, with zero-width CIs:
  # there is nothing to vary.
  df <- generate_data(data.frame(age = 10, raw_titer = 40), cut_age = c(0, 100))

  result <- ImmuPop_est_timepoint(
    df = df, protect_c = rep(0.5, 4), protect_a = rep(0.5, 4),
    age_prop = 1, contact_matrix = matrix(10, nrow = 1, ncol = 1),
    sim_num = 200, seed = 1
  )

  gmt <- result[result$estimator == "GMT", ]
  expect_equal(gmt$value, 40)
  expect_equal(gmt$CI_lwr, 40)
  expect_equal(gmt$CI_upr, 40)

  prop5 <- result[result$estimator == "prop_5", ]
  expect_equal(prop5$value, 1)
  expect_equal(prop5$CI_lwr, 1)

  # Same for a group of one inside a multi-group slice (the shipped data hits
  # this at 97 of its 190 time points).
  df2 <- generate_data(
    data.frame(age = c(10, rep(70, 20)), raw_titer = c(40, rep(5, 20))),
    cut_age = c(0, 18, 100)
  )
  res2 <- ImmuPop_est_timepoint(
    df2, protect_c = rep(0.5, 4), protect_a = rep(0.5, 4),
    age_prop = c(0.5, 0.5), contact_matrix = matrix(10, nrow = 2, ncol = 2),
    sim_num = 200, seed = 1
  )
  # Child group is always GMT 40, adults always 5 -> weighted GMT = sqrt(200)
  gmt2 <- res2[res2$estimator == "GMT", ]
  expect_equal(gmt2$value, sqrt(40 * 5), tolerance = 1e-8)
  expect_equal(gmt2$CI_lwr, gmt2$CI_upr, tolerance = 1e-8)
})

## 7. Children vs adults ---------------------------------------------------------

test_that("protect_c applies only to the first age group and protect_a to the rest", {
  skip_if_not_installed("MCMCpack")

  # Every other estimation test passes protect_c == protect_a, so a broken
  # `z <- if (j <= 1) z1 else z2` branch would go unnoticed.
  df <- rbind(
    data.frame(age = rep(10, 30), raw_titer = rep(1280, 30)),   # children, level 9
    data.frame(age = rep(70, 30), raw_titer = rep(1280, 30))    # adults,   level 9
  )
  df <- generate_data(df, cut_age = c(0, 18, 100))

  only_children <- c(rep(0, 8), 1)   # protects at level 9
  never         <- rep(0, 9)

  res_c <- ImmuPop_est_timepoint(df, protect_c = only_children, protect_a = never,
                                 age_prop = c(0.25, 0.75),
                                 contact_matrix = matrix(10, 2, 2),
                                 sim_num = 200, seed = 3)
  res_a <- ImmuPop_est_timepoint(df, protect_c = never, protect_a = only_children,
                                 age_prop = c(0.25, 0.75),
                                 contact_matrix = matrix(10, 2, 2),
                                 sim_num = 200, seed = 3)

  # Only the children's weight (0.25) counts when protect_c protects.
  expect_equal(res_c$value[res_c$estimator == "pop_immun"], 0.25, tolerance = 0.02)
  # Only the adults' weight (0.75) counts when protect_a protects.
  expect_equal(res_a$value[res_a$estimator == "pop_immun"], 0.75, tolerance = 0.02)
})

## 8. Input validation hardening --------------------------------------------------

test_that("a character agegp1 is refused (lexicographic order scrambles age groups)", {
  df <- generate_data(
    data.frame(age = c(rep(10, 4), rep(30, 4), rep(70, 4)), raw_titer = rep(10, 12)),
    cut_age = c(5, 18, 50, 100)
  )
  # "[18,50)" sorts before "[5,18)", which would hand protect_c to the adults.
  df_chr <- df
  df_chr$agegp1 <- as.character(df_chr$agegp1)
  expect_error(
    validate_estimation_inputs(df_chr, c(0, 0.5), c(0, 0.5), c(0.2, 0.4, 0.4),
                               matrix(1, 3, 3), 100),
    "must be a factor"
  )
})

test_that("validation rejects non-finite and out-of-range numeric inputs", {
  df <- generate_data(data.frame(age = c(10, 70), raw_titer = c(10, 20)),
                      cut_age = c(0, 18, 100))
  ok <- c(0, 0.5, 0.6)

  expect_error(validate_estimation_inputs(df, ok, ok, c(0.5, NA_real_), matrix(1, 2, 2), 100),
               "NA, NaN or Inf")
  expect_error(validate_estimation_inputs(df, ok, ok, c(-0.5, 1.5), matrix(1, 2, 2), 100),
               "negative proportions")
  expect_error(validate_estimation_inputs(df, ok, ok, c(0.2, 0.8), matrix(1, 2, 2), NA_real_),
               "positive integer")
  expect_error(validate_estimation_inputs(df, ok, ok, c(0.2, 0.8), matrix(1, 2, 2), Inf),
               "positive integer")
  expect_error(validate_estimation_inputs(df, ok, ok, c(0.2, 0.8), matrix(1, 2, 2), 1.5),
               "positive integer")
  expect_error(validate_estimation_inputs(df, c(0, 0.5, 2), ok, c(0.2, 0.8), matrix(1, 2, 2), 100),
               "between 0 and 1")
  expect_error(validate_estimation_inputs(df, ok, ok, c(0.2, 0.8), matrix(0, 2, 2), 100),
               "positive dominant eigenvalue")
  expect_error(validate_estimation_inputs(df, ok, ok, c(0.2, 0.8), matrix(-1, 2, 2), 100),
               "negative contact rates")
})

test_that("validation rejects a raw_titer that is NA or non-positive", {
  df <- generate_data(data.frame(age = c(10, 70), raw_titer = c(10, 20)),
                      cut_age = c(0, 18, 100))
  ok <- c(0, 0.5, 0.6)

  df_na <- df; df_na$raw_titer[1] <- NA_real_
  expect_error(validate_estimation_inputs(df_na, ok, ok, c(0.2, 0.8), matrix(1, 2, 2), 100),
               "NA, NaN or Inf")

  # titer_level left valid on purpose: the two columns can be edited apart.
  df_zero <- df; df_zero$raw_titer[1] <- 0
  expect_error(validate_estimation_inputs(df_zero, ok, ok, c(0.2, 0.8), matrix(1, 2, 2), 100),
               "raw_titer' <= 0")
})

test_that("an asymmetric contact matrix with complex eigenvalues still gives R0", {
  skip_if_not_installed("MCMCpack")

  # Eigenvalues 11 and -4 +/- 5*sqrt(3)i: max() on the complex vector used to abort.
  cm <- matrix(c(1, 10, 0, 0, 1, 10, 10, 0, 1), nrow = 3, byrow = TRUE)
  df <- generate_data(
    data.frame(age = c(10, 10, 30, 30, 70, 70), raw_titer = rep(10, 6)),
    cut_age = c(0, 18, 50, 100)
  )
  result <- ImmuPop_est_timepoint(df, c(0, 0.2), c(0, 0.2), c(0.2, 0.4, 0.4),
                                  cm, sim_num = 50, seed = 1)
  expect_equal(nrow(result), 4)
  expect_true(all(is.finite(result$value)))
})

test_that("fill_matrix rejects duplicate column names", {
  orig <- matrix(c(1, 2), nrow = 1, dimnames = list(NULL, c("1", "1")))
  expect_error(fill_matrix(orig, n_row = 1, n_col = 2), "duplicate column name")
})

test_that("weighted helpers refuse rows whose age group is NA", {
  df <- generate_data(data.frame(age = c(10, 30, 120), raw_titer = c(10, 40, 20)),
                      cut_age = c(0, 18, 100))
  expect_true(any(is.na(df$agegp1)))
  expect_error(weighted_gmt(df, c(0.2, 0.8)), "agegp1' = NA")
  expect_error(weighted_prop_HImorethan5(df, c(0.2, 0.8)), "agegp1' = NA")
})

test_that("est_timeseries reports when no time point has all age groups", {
  skip_if_not_installed("MCMCpack")
  df <- generate_data(
    data.frame(age = c(10, 30), raw_titer = c(10, 20), time = c(1, 2)),
    cut_age = c(0, 18, 100)
  )
  expect_error(
    ImmuPop_est_timeseries(df, c(0, 0.2, 0.3), c(0, 0.2, 0.3), c(0.2, 0.8),
                           matrix(10, 2, 2), sim_num = 10),
    "No time point contains all"
  )
})

test_that("est_timeseries skips time points that only reach the age-group count via NA", {
  skip_if_not_installed("MCMCpack")

  # time 1: two real groups. time 2: one real group plus an out-of-range age.
  # length(unique(agegp1)) counted the NA as a second group, so time 2 passed
  # the filter and the per-time-point validator then aborted the whole series.
  raw <- data.frame(
    age       = c(10, 10, 30, 30, 30, 30, 120),
    raw_titer = c(10, 20, 10, 20, 10, 20, 40),
    time      = c(1, 1, 1, 1, 2, 2, 2)
  )
  df <- generate_data(raw, cut_age = c(0, 18, 100))
  expect_true(any(is.na(df$agegp1)))

  expect_warning(
    result <- ImmuPop_est_timeseries(df, c(0, 0.2, 0.3, 0.5), c(0, 0.2, 0.3, 0.5),
                                     c(0.2, 0.8), matrix(10, 2, 2), sim_num = 20, seed = 1),
    "outside the range of 'cut_age'"
  )
  expect_equal(unique(result$time), 1)
  expect_equal(nrow(result), 4)
})

## 9. Round-3 fixes ---------------------------------------------------------------

test_that("plot functions exclude out-of-range ages instead of reporting NA", {
  # agegp1 == <group> is NA for an out-of-range row, and base-R indexing appends
  # that NA to EVERY group, inflating n and making every summary statistic NA.
  df <- generate_data(
    data.frame(age = c(10, 12, 30, 35, 120), raw_titer = c(10, 20, 40, 80, 10)),
    cut_age = c(0, 18, 100)
  )
  tmp <- tempfile(fileext = ".pdf"); grDevices::pdf(tmp)
  on.exit({grDevices::dev.off(); unlink(tmp)}, add = TRUE)

  expect_warning(res <- plot_titer_jitter(df), "outside the range of 'cut_age'")
  expect_equal(res$n, c(2L, 2L))
  expect_true(all(is.finite(res$GMT)))
  expect_true(all(is.finite(res$CI_lwr)))

  expect_warning(plot_titer_dist(df), "outside the range of 'cut_age'")
})

test_that("est_baseline reports an empty slice instead of crashing in arrange()", {
  skip_if_not_installed("MCMCpack")

  # split(drop = TRUE) collapses epi_list to list() on a 0-row frame, and
  # bind_rows(list()) then reaches dplyr::arrange() with no 'estimator' column.
  df <- generate_data(
    data.frame(age = 10, raw_titer = 10, epi = factor(1, levels = c("1", "2")),
               baseline = "no"),
    cut_age = c(0, 100)
  )
  expect_error(
    ImmuPop_est_baseline(df[df$baseline == "yes", ], c(0, 0.2), c(0, 0.2), 1,
                         matrix(10, 1, 1), sim_num = 10),
    "has 0 rows"
  )
})

test_that("generate_data rejects a cut_age that cut() would read as a bin count", {
  raw <- data.frame(age = c(10, 30), raw_titer = c(10, 20))
  # cut(age, breaks = 18) means "18 equal-width bins", not "one breakpoint".
  expect_error(generate_data(raw, cut_age = 18), "at least 2 age breakpoints")
  expect_error(generate_data(raw, cut_age = c(100, 0)), "strictly increasing")
  expect_error(generate_data(raw, cut_age = c(0, NA)), "NA or NaN")
  # Inf, by contrast, is a legitimate open-ended top break.
  expect_equal(levels(generate_data(raw, cut_age = c(0, 18, Inf))$agegp1),
               c("[0,18)", "[18,Inf)"))
  expect_error(generate_data(data.frame(age = 10), cut_age = c(0, 100)), "raw_titer")
})

test_that("fill_matrix rejects non-matrix input and a zero n_col", {
  expect_error(fill_matrix(c(1, 2), n_row = 1, n_col = 2), "must be a matrix")
  expect_error(fill_matrix(table(c(1, 1, 2)), n_row = 1, n_col = 2), "must be a matrix")
  expect_error(fill_matrix(matrix(0, 2, 0), n_row = 2, n_col = 0), "positive whole number")
  # A 0-column matrix has nothing to place and needs no column names.
  expect_equal(dim(fill_matrix(matrix(0, 2, 0), n_row = 2, n_col = 3)), c(2L, 3L))
})

test_that("weighted helpers require a factor agegp1 and refuse empty levels", {
  df_chr <- data.frame(raw_titer = c(160, 10, 10),
                       agegp1 = c("[5,18)", "[18,50)", "[50,100)"))
  expect_error(weighted_gmt(df_chr, c(0.8, 0.1, 0.1)), "must be a factor")
  expect_error(weighted_prop_HImorethan5(df_chr, c(0.8, 0.1, 0.1)), "must be a factor")

  # Empty level: sort(unique()) dropped it, so a 2-element age_prop passed.
  df_empty <- generate_data(
    data.frame(age = c(30, 70), raw_titer = c(10, 20)), cut_age = c(0, 18, 50, 100)
  )
  expect_error(weighted_gmt(df_empty, c(0.5, 0.5)), "no observations")
})

test_that("age_prop given as a matrix is refused by validation", {
  df <- generate_data(data.frame(age = c(10, 70), raw_titer = c(10, 20)),
                      cut_age = c(0, 18, 100))
  # is.numeric() is TRUE for a matrix; it used to fail later at %*%.
  expect_error(
    validate_estimation_inputs(df, c(0, 0.5, 0.6), c(0, 0.5, 0.6),
                               matrix(c(0.2, 0.8), nrow = 1), matrix(10, 2, 2), 100),
    "not a matrix or array"
  )
})

## 10. child_groups ---------------------------------------------------------------

test_that("child_groups decides which age groups get protect_c", {
  skip_if_not_installed("MCMCpack")

  # cut_age = c(0, 5, 18, 65, 100) splits children across groups 1 and 2, but
  # `if (j <= 1)` only ever gave protect_c to group 1, so [5,18) silently got
  # the adult protection curve.
  df <- rbind(
    data.frame(age = rep(2, 30),  raw_titer = rep(1280, 30)),   # [0,5)    child
    data.frame(age = rep(10, 30), raw_titer = rep(1280, 30)),   # [5,18)   child
    data.frame(age = rep(30, 30), raw_titer = rep(1280, 30)),   # [18,65)  adult
    data.frame(age = rep(70, 30), raw_titer = rep(1280, 30))    # [65,100) adult
  )
  d  <- generate_data(df, cut_age = c(0, 5, 18, 65, 100))
  only_child <- c(rep(0, 8), 1)   # protects at level 9 only
  never      <- rep(0, 9)
  ap <- c(0.10, 0.15, 0.60, 0.15)

  run <- function(cg) {
    res <- ImmuPop_est_timepoint(d, only_child, never, ap, matrix(10, 4, 4),
                                 sim_num = 300, seed = 7, child_groups = cg)
    res$value[res$estimator == "pop_immun"]
  }

  # Only group 1's weight counts by default; groups 1 and 2 together with 1:2.
  expect_equal(run(1L),  0.10, tolerance = 0.02)
  expect_equal(run(1:2), 0.25, tolerance = 0.02)

  # Non-prefix and non-contiguous selections. Without these, `j <= max(...)` or
  # `j <= length(child_groups)` in place of `j %in% child_groups` passes every
  # test above while giving protect_c to the wrong groups.
  expect_equal(run(2L),       0.15, tolerance = 0.02)
  expect_equal(run(c(1L, 3L)), 0.70, tolerance = 0.02)
  expect_equal(run(4L),       0.15, tolerance = 0.02)

  # The default must reproduce the old hard-coded behaviour exactly.
  expect_identical(
    ImmuPop_est_timepoint(d, only_child, never, ap, matrix(10, 4, 4), sim_num = 50, seed = 7),
    ImmuPop_est_timepoint(d, only_child, never, ap, matrix(10, 4, 4), sim_num = 50, seed = 7,
                          child_groups = 1L)
  )

  expect_error(run(0),   "between 1 and 4")
  expect_error(run(5),   "between 1 and 4")
  expect_error(run(2.5), "whole-number age-group indices")
  expect_error(run(integer(0)), "whole-number age-group indices")
})

test_that("child_groups is honoured by est_baseline and est_timeseries", {
  skip_if_not_installed("MCMCpack")

  mk <- function(times) do.call(rbind, lapply(times, function(t) rbind(
    data.frame(age = rep(2, 8),  raw_titer = rep(1280, 8), time = t, epi = 1, baseline = "yes"),
    data.frame(age = rep(10, 8), raw_titer = rep(1280, 8), time = t, epi = 1, baseline = "yes"),
    data.frame(age = rep(30, 8), raw_titer = rep(1280, 8), time = t, epi = 1, baseline = "yes"),
    data.frame(age = rep(70, 8), raw_titer = rep(1280, 8), time = t, epi = 1, baseline = "yes")
  )))
  d <- generate_data(mk(c(1, 2)), cut_age = c(0, 5, 18, 65, 100))
  only_child <- c(rep(0, 8), 1); never <- rep(0, 9)
  ap <- c(0.10, 0.15, 0.60, 0.15)

  bl1 <- ImmuPop_est_baseline(d, only_child, never, ap, matrix(10, 4, 4), sim_num = 200, seed = 5)
  bl2 <- ImmuPop_est_baseline(d, only_child, never, ap, matrix(10, 4, 4), sim_num = 200, seed = 5,
                              child_groups = 1:2)
  expect_equal(bl1$value[bl1$estimator == "pop_immun"], 0.10, tolerance = 0.02)
  expect_equal(bl2$value[bl2$estimator == "pop_immun"], 0.25, tolerance = 0.02)

  ts1 <- ImmuPop_est_timeseries(d, only_child, never, ap, matrix(10, 4, 4), sim_num = 200, seed = 5)
  ts2 <- ImmuPop_est_timeseries(d, only_child, never, ap, matrix(10, 4, 4), sim_num = 200, seed = 5,
                                child_groups = 1:2)
  expect_equal(ts1$value[ts1$estimator == "pop_immun"], rep(0.10, 2), tolerance = 0.02)
  expect_equal(ts2$value[ts2$estimator == "pop_immun"], rep(0.25, 2), tolerance = 0.02)
})

## 11. age_prop normalisation, cut_age = Inf, 1-D table age_prop ----------------

test_that("age_prop is normalised, so a sum within tolerance cannot inflate GMT", {
  skip_if_not_installed("MCMCpack")

  # age_prop only has to sum to 1 within 0.01. weighted_gmt() raises the titers
  # to sum(age_prop), so c(0.336, 0.336, 0.336) (sum 1.008) used to report a GMT
  # of 1355 from subjects who all sat at 1280, with prop_5 and pop_immun > 1.
  d <- generate_data(
    data.frame(age = c(rep(10, 10), rep(30, 10), rep(70, 10)), raw_titer = 1280),
    cut_age = c(0, 18, 50, 100)
  )
  slack <- ImmuPop_est_timepoint(d, rep(1, 9), rep(1, 9), c(0.336, 0.336, 0.336),
                                 matrix(10, 3, 3), sim_num = 50, seed = 3)
  exact <- ImmuPop_est_timepoint(d, rep(1, 9), rep(1, 9), rep(1 / 3, 3),
                                 matrix(10, 3, 3), sim_num = 50, seed = 3)

  expect_equal(slack$value[slack$estimator == "GMT"], 1280)
  expect_lte(slack$value[slack$estimator == "prop_5"], 1)
  expect_lte(slack$value[slack$estimator == "pop_immun"], 1)
  expect_equal(slack$value, exact$value, tolerance = 1e-8)
})

test_that("weighted helpers refuse counts in place of proportions", {
  d <- generate_data(data.frame(age = c(10, 30, 70), raw_titer = 1280),
                     cut_age = c(0, 18, 50, 100))

  # Counts used to be accepted and returned Inf (GMT) and 100 (proportion),
  # because neither helper normalised or checked the sum.
  expect_error(weighted_gmt(d, c(20, 40, 40)), "sum to approximately 1")
  expect_error(weighted_prop_HImorethan5(d, c(20, 40, 40)), "sum to approximately 1")
  expect_equal(weighted_gmt(d, rep(1 / 3, 3)), 1280)
  expect_equal(weighted_prop_HImorethan5(d, rep(1 / 3, 3)), 1)

  # A 1-D table is a vector with dim, and is accepted; a matrix is not.
  expect_equal(weighted_gmt(d, prop.table(table(d$agegp1))), 1280)
  expect_error(weighted_gmt(d, matrix(rep(1 / 3, 3), nrow = 1)),
               "non-negative, finite numeric proportions")
})

test_that("age_prop may be a 1-D table from prop.table(table(...))", {
  skip_if_not_installed("MCMCpack")

  # prop.table(table(df$agegp1)) has dim of length 1, which !is.null(dim(x))
  # rejected as "a matrix or array" even though it is conformable with %*%.
  d <- generate_data(
    data.frame(age = c(rep(10, 10), rep(30, 10), rep(70, 10)), raw_titer = 1280),
    cut_age = c(0, 18, 50, 100)
  )
  ap <- prop.table(table(d$agegp1))
  res <- ImmuPop_est_timepoint(d, rep(1, 9), rep(1, 9), ap, matrix(10, 3, 3),
                               sim_num = 50, seed = 3)
  expect_equal(res$value, ImmuPop_est_timepoint(d, rep(1, 9), rep(1, 9), as.numeric(ap),
                                                matrix(10, 3, 3), sim_num = 50,
                                                seed = 3)$value)
  expect_equal(nrow(res), 4L)
  expect_true(all(is.finite(res$value)))
})

test_that("cut_age accepts Inf as an open-ended top break", {
  # Inf is the idiomatic way to keep the oldest ages out of agegp1 = NA, and
  # !is.finite() refused it.
  d <- generate_data(data.frame(age = c(10, 30, 90), raw_titer = c(10, 20, 40)),
                     cut_age = c(0, 18, 65, Inf))
  expect_equal(levels(d$agegp1), c("[0,18)", "[18,65)", "[65,Inf)"))
  expect_false(any(is.na(d$agegp1)))

  expect_error(generate_data(data.frame(age = 10, raw_titer = 10), c(0, 18, NA)),
               "must not contain NA or NaN")
  expect_error(generate_data(data.frame(age = 10, raw_titer = 10), c(0, Inf, 18)),
               "strictly increasing")
})

test_that("ImmuPop_raw_data is one dataset, whichever way it is reached", {
  # A 12-row object of the same name in R/objects.R used to mask the 600-row
  # dataset, so ImmuPop::ImmuPop_raw_data and data(...) disagreed.
  e <- new.env()
  data("ImmuPop_raw_data", package = "ImmuPop", envir = e)
  expect_equal(nrow(e$ImmuPop_raw_data), 600L)
  expect_equal(ImmuPop::ImmuPop_raw_data, e$ImmuPop_raw_data)
})
