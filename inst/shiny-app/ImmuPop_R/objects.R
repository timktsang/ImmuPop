#' Example Data for Baseline Immunity
#'
#' A data frame that contains example data for baseline immunity estimation.
#' It includes information about time points, baseline status, age groups, and raw titers.
#'
#' @format A data frame with 600 rows and 6 columns:
#' \describe{
#'   \item{uid}{Integer, subject id.}
#'   \item{time}{Integer, representing the time point.}
#'   \item{epi}{Integer, epidemic number (1 or 2).}
#'   \item{baseline}{Character, indicating baseline status ("yes" or "no").}
#'   \item{raw_titer}{Integer, raw titer values for the immunity estimation.}
#'   \item{age}{Integer, age of subject in years.}
#' }
"ImmuPop_raw_data"


#' Age Proportions in the Population
#'
#' A vector representing the proportion of individuals in each age group for the population.
#' This is used for calculating immunity estimates for children and adults.
#'
#' @format A numeric vector of length p, representing the age group proportions.
#' @docType data
#' @keywords datasets
#' @export
age_prop <- c(0.2, 0.8)

#' Contact Matrix Between Age Groups
#'
#' A matrix representing the contact rates between different age groups in the population.
#' This matrix is used to estimate population immunity and disease transmission dynamics.
#'
#' @format A numeric matrix with dimensions [p x p] where rows and columns represent age groups.
#' @docType data
#' @keywords datasets
#' @export
contact_matrix <- matrix(c(22, 16, 28, 120), nrow = 2, byrow = TRUE)



#' Protection Effect in the Population
#'
#' A vector representing the protection effect for children and adults.
#' This is used for immunity estimation.
#'
#' @format A numeric vector of length k, each represent protection effect from k-th antibody titer level,
#' for children.
#' @docType data
#' @keywords datasets
#' @export
protect_c <- c(0, 0.2, 0.3, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75)



#' Protection Effect in the Population
#'
#' A vector representing the protection effect for children and adults.
#' This is used for immunity estimation.
#'
#' @format A numeric vector of length k, each represent protection effect from k-th antibody titer level,
#' for adult.
#' @docType data
#' @keywords datasets
#' @export
protect_a <- c(0, 0.2, 0.3, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75)
