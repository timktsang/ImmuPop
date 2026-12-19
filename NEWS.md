# ImmuPop 0.1.3

## Bug fixes (affect reported estimates)

* `ImmuPop_est_timepoint()` bootstrapped each age group with
  `sample(agegp1_titer, size = length(agegp1_titer), replace = TRUE)`. When an
  age group had exactly **one** subject, `sample()` treats a length-1 numeric
  `x >= 1` as `1:x`, so that subject's titer was resampled uniformly from
  `1, 2, ..., raw_titer` instead of being returned. `GMT` was pulled towards the
  bottom of the dilution series (often below the assay floor of 5) and `prop_5`
  towards 0, with grossly inflated CIs. This was not a rare edge case: in the
  bundled `ImmuPop_raw_data`, **97 of 190 time points** have an age group of one
  under `cut_age = c(0, 18, 100)`, including `time == 2` as used in the vignette,
  `plot.R` and `ImmuPop_result()`; at `time == 15` with
  `cut_age = c(0, 18, 50, 100)` -- the slice in `ImmuPop_est_timepoint()`'s own
  examples -- *all three* groups have one subject. Resampling is now done by
  index (`agegp1_titer[sample.int(length(agegp1_titer), replace = TRUE)]`).
  **`GMT` and `prop_5` values change** wherever any age group had one subject.

* `ImmuPop_est_timepoint()` never normalised `age_prop`, which only has to sum
  to 1 within 0.01. `weighted_gmt()` raises the titers to `sum(age_prop)`, so
  that slack is a ~7% error at the top of the dilution series, and a sum above
  1 let `pop_immun` and `prop_5` exceed 1. With every subject at the assay
  ceiling of 1280 and `age_prop = c(0.336, 0.336, 0.336)` (sum 1.008), `GMT`
  came back as 1355 -- above every observation -- with `prop_5` and
  `pop_immun` at 1.008. This was not hypothetical: the Shiny app's own default,
  `rep(round(1/n, 3), n)`, sums to 1.002 for 6 age groups and 1.005 for 15.
  `age_prop` is now normalised exactly after validation. **`GMT`, `prop_5` and
  `pop_immun` change** wherever `age_prop` did not sum to exactly 1.

* `ImmuPop_est_timepoint()` computed the baseline R0 as
  `max(eigen(contact_matrix)$values)` without `Re()`. An asymmetric but
  otherwise valid non-negative contact matrix can have a complex conjugate pair
  of subdominant eigenvalues, and `max()` rejects a complex vector, aborting the
  estimate. (Line 111 already had the `Re()`; line 110 did not.)

* A **character** `agegp1` column is now refused. Age groups are ordered with
  `sort()`, which for a character vector is lexicographic: `"[18,50)"` sorts
  before `"[5,18)"`, and `"adult"` before `"child"`. Whichever group landed in
  position 1 received `age_prop[1]`, row/column 1 of `contact_matrix` and
  `protect_c`, so saving `generate_data()` output through `write.csv()` and
  reading it back silently handed the children's weight and protection curve to
  an adult group. `generate_data()` returns a factor whose levels follow
  `cut_age`; that is now required.

* `weighted_gmt()`, `weighted_prop_HImorethan5()`, `plot_titer_dist()` and
  `plot_titer_jitter()` all mishandled rows whose `agegp1` was `NA` (an `age`
  outside the range of `cut_age`). `sort(unique())` drops `NA`, so the length
  check still passed, and then `agegp1 == <group>` evaluated to `NA` for those
  rows and base-R indexing appended an `NA` to *every* group's titers:
  `weighted_prop_HImorethan5()` returned `NA` for the whole population, and
  `plot_titer_jitter()` reported `NA` for every group's GMT and CI while
  overstating every group's `n`. The two exported weighted helpers now refuse
  such rows; the two plot functions exclude them with a warning.

* `weighted_gmt()` and `weighted_prop_HImorethan5()` also now require a factor
  `agegp1` (same reason as the estimators) and refuse an age-group level with no
  observations, which `sort(unique())` used to drop silently -- letting a
  too-short `age_prop` through and shifting every weight one group early.

* `ImmuPop_est_timepoint()` computed population immunity with
  `rowSums(imp_my_virus * age_prop)`, which recycles `age_prop` down the
  simulation rows instead of matching it to the age-group columns. Each
  simulation therefore applied the weights to the wrong age groups (or, when
  `sim_num` was a multiple of the number of age groups, a single weight to all
  of them). The point estimate collapsed towards the *unweighted* mean of the
  age groups and the 95% CI was inflated by the permutation noise. Now computed
  as `imp_my_virus %*% age_prop`. **`pop_immun` values change**; `RR_R0`, `GMT`
  and `prop_5` are unaffected.

* `fill_matrix()` dropped column names it could not match and then copied the
  remaining columns **by position**, so the counts of every titer level after
  an unmatched one were written into the wrong level and some individuals were
  silently lost. Columns are now placed by name, and an unmatched name is an
  error. This was triggered by `raw_titer` off the doubling-dilution scale
  (0, 2.5, 30, ...) or by a titer level above `length(protect_c)`.

* `weighted_gmt()` and `weighted_prop_HImorethan5()` paired age groups with
  `age_prop` in order of appearance (`unique()`) rather than age-group order
  (`sort(unique())`). Calling them directly on a data frame whose rows did not
  start with the youngest group gave silently wrong weights. They also now
  reject an `age_prop` whose length does not match the number of age groups.
  (Estimates produced through the three `ImmuPop_est_*()` functions were not
  affected, because those build an already-sorted data frame.)

* An age-group level with no observations in the data is now refused with a
  message naming the empty group, instead of failing with
  `invalid 'times' argument` from `rep()`. It is deliberately *not* dropped
  automatically: age groups map to `age_prop`, `contact_matrix` and the
  children/adult protection split by position, so dropping an empty group
  would promote the next one to "children" and give it `protect_c` together
  with the children's population weight.

* An `age` outside the range of `cut_age` (`agegp1 = NA`) is now reported as
  such, rather than surfacing later as an unrelated age-group count mismatch.

* `validate_estimation_inputs()` now rejects `titer_level` values that are not
  positive whole numbers, and protection vectors shorter than the highest
  observed titer level, instead of letting the data be silently mis-binned.

## New features

* The three `ImmuPop_est_*()` functions gain a `child_groups` argument naming
  which age-group positions receive `protect_c`; every other group receives
  `protect_a`. Previously `if (j <= 1)` hard-coded "children" as the first age
  group only, so a `cut_age` that splits children across several groups --
  `c(0, 5, 18, 65, 100)`, for instance -- silently gave `[5,18)` the *adult*
  protection curve, understating immunity in the children it was meant to
  describe. The default, `child_groups = 1L`, reproduces the old behaviour
  exactly (verified bit-for-bit against an explicit `child_groups = 1L`), so no
  existing call changes.

## Example data

* `ImmuPop::ImmuPop_raw_data` now returns the same 600-row dataset as
  `data("ImmuPop_raw_data")`. A separate 12-row object of the same name,
  defined in `R/objects.R` and exported, used to mask it, so the two ways of
  getting the example data gave different results.

* Removed `data/ImmuPop_raw_data.csv`. It held a different dataset (917 rows)
  from the `.rda` of the same name and was never loaded by `data()`.

## Input validation

Values that used to be accepted and then produced a nonsensical estimate or an
error from deep inside `eigen()`, `quantile()` or `log()` are now reported at the
call:

* `raw_titer` is checked (it was not, even though `titer_level` was): `NA`,
  `NaN`, `Inf`, non-numeric, and `<= 0` are refused. A valid `titer_level` does
  not imply a valid `raw_titer`, since the two columns can be edited apart.
* `age_prop`: `NA`/`NaN`/`Inf` and negative proportions. Previously
  `c(-0.5, 1.5)` passed the "sums to 1" check and produced out-of-range
  `pop_immun` and `prop_5`, and `c(0.5, NA)` crashed inside the validator's own
  `if ()` with "missing value where TRUE/FALSE needed".
* `contact_matrix`: non-numeric, `NA`/`NaN`/`Inf`, negative rates, and an
  all-zero matrix (which gave `r0 == 0` and then `0/0` in the R0 reduction).
* `protect_c`/`protect_a`: empty, `NA`/`NaN`/`Inf`, and values outside `[0, 1]`.
* `sim_num`: `NA`, `NaN`, `Inf`, and non-integers such as `1.5` (which was
  silently truncated to 1).
* `ImmuPop_est_timeseries()` reports when no time point contains all age groups,
  instead of failing in `dplyr::arrange()` with "object 'estimator' not found".
* `ImmuPop_est_baseline()` splits on `epi` with `drop = TRUE`, so an unused
  factor level left over from subsetting no longer produces a 0-row group.
* `fill_matrix()` refuses duplicate column names, which name-based assignment
  would otherwise read once and silently discard the second column of. It also
  refuses a non-matrix `original_matrix` (a vector gave `ncol() == NULL` and a
  1-D table `NA`, each failing with an unrelated base-R message), validates
  `n_row`/`n_col`, and no longer builds column names with `1:n_col`, which for
  `n_col = 0` was `c(1, 0)` and did not fit the matrix.

* `generate_data()` validates `cut_age`: `cut()` reads a single break as "make
  that many equal-width bins", so `cut_age = 18` silently produced 18 age groups
  instead of an error. At least 2 strictly increasing breakpoints are now
  required, and `age`/`raw_titer` must be present. `Inf` is accepted as an
  open-ended top break (`cut_age = c(0, 18, 65, Inf)`), which is how an oldest
  age group avoids leaving high ages as `agegp1 = NA`.

* `ImmuPop_est_baseline()` reports a 0-row `df_baseline`, a missing `epi`
  column, and a non-data-frame input. Together with `drop = TRUE` this avoids
  reaching `dplyr::arrange()` with an empty result, which failed with
  `object 'estimator' not found`. Rows with `epi = NA`, previously dropped
  silently by `split()`, are now reported.

* `age_prop` must be a vector: `is.numeric()` is `TRUE` for a matrix, so a
  1-row matrix passed every check and then failed at `imp_my_virus %*% age_prop`
  with `non-conformable arguments`. Only 2-D and higher objects are refused; a
  1-D table, as `prop.table(table(df$agegp1))` returns, carries a `dim` of
  length 1, is conformable with `%*%`, and is accepted.

* `weighted_gmt()` and `weighted_prop_HImorethan5()` now require `age_prop` to
  sum to approximately 1, the same check the three estimators make. Counts such
  as `c(20, 40, 40)` used to be accepted and returned an infinite GMT and a
  proportion of 100, since neither helper normalises its weights.

## Performance

* `ImmuPop_est_timepoint()` drew a full `sim_num` x `k` Dirichlet sample inside
  a nested loop for every `(simulation, age group)` pair and kept a single row
  of it, making the MCMC step O(`sim_num`^2). It now draws once per age group,
  which is statistically identical and removes the quadratic term. Measured on
  3 age groups: 1.34 s -> 0.74 s per time point at `sim_num = 500`, and
  3.77 s -> 1.54 s at `sim_num = 1000`; the gap widens as `sim_num` grows.
  Bootstrap resampling is now the dominant cost.

  Note that this changes how many random numbers are drawn, so a given `seed`
  no longer reproduces the numbers from 0.1.2 and earlier. Together with the
  change to how the bootstrap draws its indices, every estimator's exact values
  differ from 0.1.2 even where the distribution is unchanged.

## Shiny app

* The number of protection inputs was `length(unique(titer_level))` (distinct
  observed levels) rather than `max(titer_level)`. When an uploaded dataset was
  missing an intermediate titer level, the protection vectors came out too
  short and the highest (most protected) titer group was silently discarded,
  biasing immunity downwards. Titer labels are now derived from the level
  itself rather than from a fixed list.

* Column detection was case-insensitive but the analysis code read `df$age` and
  `df$raw_titer` verbatim, so a header such as `Age` passed detection, hid the
  column-mapping UI, and then failed with `object 'age' not found`. Recognised
  headers are now normalised on upload.

* The `age_prop` sum tolerance in the app (0.05) no longer disagrees with the
  package's (0.01).

* Header normalisation no longer produces duplicate column names: a CSV
  carrying both `Age` and `age`, or both `Age` and `AGE`, used to end up with
  two `age` columns, which `dplyr::mutate()` inside `generate_data()` refuses.

* Time-point and baseline subsetting uses `which()`. `df$time == x` is `NA` for
  a row whose `time` is `NA`, and base-R `[` turns each `NA` into an all-`NA`
  phantom row, so one unrelated `NA` made a valid time point fail with a
  message about ages outside `cut_age`.

* Warnings raised during estimation (rows excluded because an `age` falls
  outside `cut_age`, or `epi` is `NA`) are surfaced in the app. Previously the
  app reported "Analysis complete!" while those subjects had been dropped, and
  the warning reached only the R console.

* Clicking *Run Analysis* on a dataset whose `raw_titer` is entirely below 5
  crashed the session (`seq_len()` on a negative length, outside the caller's
  `tryCatch()`). The parameter builder now applies the same guard as the UI.

* Age-group parameter inputs are rendered for every group implied by `cut_age`,
  not only the observed ones. Previously the preview listed three groups while
  only two sets of `age_prop` / `contact_matrix` inputs appeared, and *Run
  Analysis* then failed with "Age group(s) ... have no observations". The
  preview now also flags groups with no subjects, groups with a single subject
  (whose bootstrap CI is not meaningful), and subjects whose age falls outside
  the breakpoints entirely.

# ImmuPop 0.1.2

## Documentation

* Example protection curves (`protect_c`, `protect_a`) now assign zero
  protection to the lowest titer level (raw titer 5, i.e. HAI < 1:10). The
  previous examples used 0.1, implying protection among individuals with
  undetectable antibody. Updated in README, vignette, function examples,
  exported default objects, and Shiny app defaults; README results and
  figures regenerated accordingly.

## Shiny app

* The Shiny app is now self-contained for shinyapps.io deployment: it
  sources a bundled copy of the package functions instead of
  `library(ImmuPop)`.

# ImmuPop 0.1.1

## New features

* Four new plot functions for visualizing estimation results:
  - `plot_estimates()`: forest plot (timepoint/baseline) or multi-panel line
    plot (timeseries) with 95% CI, auto-detected from input type.
  - `plot_titer_dist()`: grouped bar chart of raw titer distributions by age
    group (HAI doubling dilutions).
  - `plot_titer_jitter()`: jitter plot of individual titers by age group with
    GMT overlay and seropositive/seroprotection threshold lines.

* Estimation functions renamed for clarity:
  - `ImmuPop_timet_est()` → `ImmuPop_est_timepoint()`
  - `ImmuPop_bsl_est()` → `ImmuPop_est_baseline()`
  - `ImmuPop_timeseries_est()` → `ImmuPop_est_timeseries()`

* Added `seed` parameter to all three estimation functions for reproducible
  bootstrap/MCMC sampling.

* Added input validation with informative error messages (empty data, age-group
  mismatches).

## Bug fixes

* Fixed `sapply()` matrix-collapse bug in `ImmuPop_est_timepoint()` when age
  groups had equal sample sizes (`simplify = FALSE`).

* Fixed toy `ImmuPop_raw_data` fixture to use realistic time values aligned
  with bundled `.rda` data.

## Infrastructure

* Removed unused `rlist` and `Matrix` dependencies.
* Modernized `DESCRIPTION` with `Authors@R` format.
* Added comprehensive test suite (100 tests via testthat).
* Added `R/validation.R` for shared input-checking helpers.

# ImmuPop 0.1.0

* Initial release accompanying Xiong et al. (accepted, *The Lancet Infectious
  Diseases*).
* Core estimation functions for population immunity, relative reduction in R0,
  geometric mean titer, and proportion seropositive.
* Bootstrap and MCMC-based Dirichlet estimation with age-structured contact
  matrices.
