#' Generate Example Data from Raw Immunity Data
#'
#' This function takes raw immunity data (including individual age and raw titer values),
#' and generates a data frame with additional columns: age group and titer level.
#' The age group is categorized based on the provided `cut_age` vector.
#' The titer level is calculated using the formula `log2(raw_titer/5) + 1`.
#' @name generate_data
#' @param ImmuPop_raw_data A data frame containing individual raw data, which must have:
#'   - `age`: individual age
#'   - `raw_titer`: raw titer values.
#' @param cut_age A numeric vector of at least 2 strictly increasing breakpoints
#'   used to categorize ages. For example, `cut_age = c(0, 18, 60, 100)` creates
#'   the age groups [0, 18), [18, 60), [60, 100). `Inf` is allowed as the last
#'   breakpoint, e.g. `c(0, 18, 65, Inf)`, for an open-ended oldest group.
#'
#' @return A data frame containing the following columns:
#'   - `agegp1`: age group based on the cut points from `cut_age`.
#'   - `titer_level`: log2 transformed titer level calculated as `log2(raw_titer / 5) + 1`.
#'
#' @export
#' @examples
#' # Example usage of generate_data with a vector for cut_age
#' raw_data <- data.frame(
#'   age = c(5, 15, 25, 40, 60),
#'   raw_titer = c(10, 50, 80, 100, 200)
#' )
#' processed_data <- generate_data(raw_data, cut_age = c(0, 18, 60, 100))
#' print(processed_data)
#'
generate_data <- function(ImmuPop_raw_data, cut_age) {
  if (!is.data.frame(ImmuPop_raw_data))
    stop("'ImmuPop_raw_data' must be a data frame.", call. = FALSE)
  if (!all(c("age", "raw_titer") %in% names(ImmuPop_raw_data)))
    stop(sprintf("'ImmuPop_raw_data' is missing required column(s): %s.",
                 paste(setdiff(c("age", "raw_titer"), names(ImmuPop_raw_data)),
                       collapse = ", ")), call. = FALSE)
  # cut() reads a single break as "make that many equal-width bins", so
  # cut_age = 18 would quietly produce 18 age groups instead of erroring.
  if (!is.numeric(cut_age) || length(cut_age) < 2)
    stop("'cut_age' must be a numeric vector of at least 2 age breakpoints, e.g. c(0, 18, 100).",
         call. = FALSE)
  # is.na(), not !is.finite(): Inf is a legitimate open-ended top break, as in
  # cut_age = c(0, 18, 65, Inf), and is how an oldest age group avoids leaving
  # high ages as agegp1 = NA. is.na() still catches NA and NaN.
  if (any(is.na(cut_age)))
    stop("'cut_age' must not contain NA or NaN.", call. = FALSE)
  if (is.unsorted(cut_age, strictly = TRUE))
    stop("'cut_age' must be strictly increasing.", call. = FALSE)

  data_example <- ImmuPop_raw_data %>%
    mutate(
      agegp1 = cut(age, breaks = c(cut_age), right = FALSE),
      titer_level = log2(raw_titer / 5) + 1
    )
  return(data_example)
}
