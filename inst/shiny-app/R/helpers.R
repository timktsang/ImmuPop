# --- Shared helpers for ImmuPop Shiny app ---

# Null-coalescing operator (if not already available)
`%||%` <- function(x, y) if (is.null(x)) y else x

# Number of protection values the data requires.
#
# protect_c[i] / protect_a[i] apply to titer LEVEL i, so the vectors must run
# from level 1 up to the highest level present, even when some level in between
# has no observations. Using the count of distinct observed levels instead would
# shorten the vectors and silently drop the top (most protected) titer groups.
.n_titer_levels <- function(processed_data) {
  if (is.null(processed_data) || is.null(processed_data$titer_level)) return(NULL)
  tl <- processed_data$titer_level
  tl <- tl[is.finite(tl)]
  if (length(tl) == 0) return(NULL)
  as.integer(max(tl))
}

# HAI labels for titer levels 1..n, matching log2(raw_titer / 5) + 1:
# level 1 = raw_titer 5 (undetectable), level i = raw_titer 5 * 2^(i - 1).
.titer_labels <- function(n_levels) {
  if (is.null(n_levels) || n_levels < 1) return(character(0))
  c("<1:10", paste0("1:", 5 * 2^(seq_len(max(n_levels - 1L, 0L)))))[seq_len(n_levels)]
}
