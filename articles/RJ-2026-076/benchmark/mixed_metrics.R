## Mixed-type imputation error metrics (paper's Evaluation section).
##
## Scored only on the cells that were made missing (the na_mask), against the
## ground-truth data frame:
##   * NRMSE  -- normalised root-mean-square error for numeric/count columns,
##     normalised by the SD of the true values of that column (the missForest
##     convention), then averaged over numeric columns. Lower is better.
##   * PFC    -- proportion of falsely classified entries for factor columns,
##     averaged over categorical columns. Lower is better.
## Returns c(nrmse = , pfc = ); a component is NA when there are no numeric / no
## categorical columns with missing cells.

mixed_errors <- function(true_df, imp_df, na_mask) {
  stopifnot(identical(dim(true_df), dim(imp_df)))
  num_nrmse <- c()
  cat_pfc   <- c()
  for (j in seq_along(true_df)) {
    miss <- na_mask[, j]
    if (!any(miss)) next
    tv <- true_df[[j]]; iv <- imp_df[[j]]
    if (is.factor(tv) || is.character(tv)) {
      cat_pfc <- c(cat_pfc,
                   mean(as.character(tv[miss]) != as.character(iv[miss])))
    } else {
      t <- as.numeric(tv[miss]); im <- as.numeric(iv[miss])
      s <- stats::sd(as.numeric(tv), na.rm = TRUE)
      if (!is.finite(s) || s == 0) s <- 1
      num_nrmse <- c(num_nrmse, sqrt(mean((t - im)^2)) / s)
    }
  }
  c(nrmse = if (length(num_nrmse)) mean(num_nrmse) else NA_real_,
    pfc   = if (length(cat_pfc))   mean(cat_pfc)   else NA_real_)
}
