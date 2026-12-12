# auto_impute uses deterministic defaults with QC samples

    Code
      imputed <- auto_impute(exp, group_col = "group")
    Message
      i Imputation method: `impute_min_prob()`
      i Reason: default for "glycoproteomics" with 30 <= n_samples <= 100.

# auto_impute handles missing group_col gracefully

    Code
      result <- auto_impute(exp, group_col = NULL)
    Message
      i Imputation method: `impute_min_prob()`
      i Reason: default for "glycoproteomics" with n_samples < 30.

# auto_impute handles non-existent group_col gracefully

    Code
      result <- auto_impute(exp, group_col = "nonexistent")
    Message
      i Imputation method: `impute_min_prob()`
      i Reason: default for "glycoproteomics" with n_samples < 30.

# auto_impute validates input

    Code
      result <- auto_impute(exp)
    Message
      i Imputation method: `impute_min_prob()`
      i Reason: default for "glycoproteomics" with n_samples < 30.

