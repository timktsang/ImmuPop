#' Fill a new matrix with values from an original matrix based on matching columns
#'
#' This function creates a new matrix of zeros with specified number of rows and columns,
#' then fills it with values from the original matrix based on matching column names.
#' Columns are matched strictly by name, so a titer level that is absent from the
#' original matrix stays zero and every present level lands in its own column.
#'
#' @param original_matrix A matrix whose values are transferred to the new matrix.
#'   Its column names must be titer levels (\code{"1"}, \code{"2"}, ...) that all
#'   exist in the new matrix; an unmatched name is an error, never a silent drop.
#' @param n_row An integer specifying the number of rows in the new matrix.
#' @param n_col An integer specifying the number of columns in the new matrix.
#' @return A matrix with values from the original matrix placed in matching columns.
#' @export
fill_matrix <- function(original_matrix, n_row, n_col) {
  # ncol() is NULL for a vector and NA for a 1-D table, either of which would
  # reach the comparisons below and fail with an unrelated base-R message.
  if (!is.matrix(original_matrix))
    stop("'original_matrix' must be a matrix.", call. = FALSE)
  if (!is.numeric(n_row) || length(n_row) != 1 || !is.finite(n_row) ||
      n_row < 0 || n_row != round(n_row))
    stop("'n_row' must be a single non-negative whole number.", call. = FALSE)
  if (!is.numeric(n_col) || length(n_col) != 1 || !is.finite(n_col) ||
      n_col < 1 || n_col != round(n_col))
    stop("'n_col' must be a single positive whole number (one per titer level).",
         call. = FALSE)

  new_matrix <- matrix(0, nrow = n_row, ncol = n_col)
  # seq_len(), not 1:n_col: 1:0 would be c(1, 0) and the dimnames would not fit.
  colnames(new_matrix) <- as.character(seq_len(n_col))

  if (ncol(original_matrix) > n_col) {
    stop("The number of columns in the original matrix is greater than the new matrix's columns")
  }
  if (nrow(original_matrix) > n_row) {
    stop("The number of rows in the original matrix is greater than the new matrix's rows")
  }

  # A 0-column matrix has nothing to place, so it needs no column names.
  if (ncol(original_matrix) == 0) return(new_matrix)

  orig_cols <- colnames(original_matrix)
  if (is.null(orig_cols)) {
    stop("'original_matrix' must have column names giving the titer level of each column.",
         call. = FALSE)
  }
  # Name-based assignment reads a duplicated name only once, so the second
  # column of that name would be dropped without a word.
  if (anyDuplicated(orig_cols) > 0) {
    stop(sprintf("'original_matrix' has duplicate column name(s): %s. Each titer level must appear once.",
                 paste(sprintf("'%s'", unique(orig_cols[duplicated(orig_cols)])), collapse = ", ")),
         call. = FALSE)
  }

  # Every column must map to a known titer level. Dropping unmatched names here
  # would silently discard individuals and shift the remaining counts into the
  # wrong titer levels, so refuse instead.
  unmatched <- orig_cols[is.na(match(orig_cols, colnames(new_matrix)))]
  if (length(unmatched) > 0) {
    stop(sprintf(
      paste0("Cannot place column(s) %s: the target matrix only has titer levels 1-%d. ",
             "Titer levels must be positive whole numbers (raw_titer on the doubling-dilution ",
             "scale 5, 10, 20, 40, ...) and 'protect_c'/'protect_a' must define one value per level."),
      paste(sprintf("'%s'", unmatched), collapse = ", "), n_col), call. = FALSE)
  }

  # Fill by name (not by position): after any reordering or gap in the titer
  # levels, column "k" of the original still lands in column "k" of the result.
  # seq_len(), not 1:nrow(): a zero-row matrix would make 1:0 == c(1, 0).
  for (nm in orig_cols) {
    new_matrix[seq_len(nrow(original_matrix)), nm] <- original_matrix[, nm]
  }

  return(new_matrix)
}
