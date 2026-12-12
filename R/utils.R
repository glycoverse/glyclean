# Input processing utilities

#' Resolve column specification to values
#'
#' This function handles both column names (strings) and direct factor/vector inputs.
#'
#' @param param The parameter to resolve (can be string, factor, or vector)
#' @param sample_info A data frame of sample annotations.
#' @param param_name The name of the parameter (for error messages)
#' @param n_samples The number of samples (for validation)
#' @param allow_null Whether NULL values are allowed
#'
#' @return The resolved values as a vector, or NULL if param is NULL and allow_null is TRUE
#' @keywords internal
.resolve_column_param <- function(
  param,
  sample_info = NULL,
  param_name = "parameter",
  n_samples = NULL,
  allow_null = TRUE
) {
  # Handle NULL case
  if (is.null(param)) {
    if (allow_null) {
      return(NULL)
    } else {
      cli::cli_abort("The {.arg {param_name}} parameter cannot be NULL.")
    }
  }

  # Handle string case (column name)
  if (is.character(param) && length(param) == 1) {
    if (is.null(sample_info)) {
      cli::cli_abort(
        "Column name '{param}' provided for {.arg {param_name}}, but no sample annotations available. Please provide a factor or vector instead."
      )
    }
    if (!param %in% colnames(sample_info)) {
      # When user explicitly provides a column name that doesn't exist, always error
      cli::cli_abort(
        "The column {.val {param}} does not exist in {.fn colData}."
      )
    }
    return(sample_info[[param]])
  }

  # Handle factor/vector case
  if (is.factor(param) || is.vector(param)) {
    if (!is.null(n_samples) && length(param) != n_samples) {
      cli::cli_abort(
        "The {.arg {param_name}} vector must have length {n_samples} (number of samples), but has length {length(param)}."
      )
    }
    return(param)
  }

  # Invalid type
  cli::cli_abort(
    "The {.arg {param_name}} parameter must be either a column name (string) or a factor/vector."
  )
}

#' Apply function with optional grouping
#'
#' This function applies a matrix function with optional grouping by a factor/vector.
#'
#' @param mat The input matrix
#' @param matrix_func The function to apply to the matrix
#' @param by_values The grouping values (factor or vector), or NULL for no grouping
#' @param ... Additional arguments passed to matrix_func
#'
#' @return Processed matrix
#' @keywords internal
.apply_by_groups <- function(mat, matrix_func, by_values = NULL, ...) {
  if (is.null(by_values)) {
    # No grouping, apply function directly
    return(matrix_func(mat, ...))
  } else {
    # Apply function by groups
    if (anyNA(by_values)) {
      cli::cli_abort("Grouping values cannot contain missing values.")
    }
    # Names are optional and may be duplicated in SummarizedExperiment.
    # Group and restore by column position so each sample keeps its own values.
    positions_grouped <- split(seq_len(ncol(mat)), by_values, drop = TRUE)
    mats_grouped <- purrr::map(positions_grouped, ~ mat[, .x, drop = FALSE])
    new_mats_grouped <- purrr::map(mats_grouped, matrix_func, ...)
    grouped_positions <- unlist(positions_grouped, use.names = FALSE)
    result_mat <- do.call(cbind, new_mats_grouped)[,
      order(grouped_positions),
      drop = FALSE
    ]
    dimnames(result_mat) <- dimnames(mat)
    return(result_mat)
  }
}

#' Check whether an object is a supported glyclean container
#'
#' @param x An object.
#'
#' @return A logical scalar.
#' @noRd
.is_glyclean_container <- function(x) {
  methods::is(x, "SummarizedExperiment")
}

#' Validate a glyclean container
#'
#' @param x An object.
#'
#' @return `x`, invisibly.
#' @noRd
.assert_glyclean_container <- function(x) {
  if (!.is_glyclean_container(x)) {
    cli::cli_abort(
      "Must inherit from class 'SummarizedExperiment'."
    )
  }
  invisible(x)
}

#' Validate a container for automatic preprocessing
#'
#' Automatic preprocessing depends on the explicit experiment type supplied by
#' `GlycomicSE` and `GlycoproteomicSE` containers.
#'
#' @param x An object.
#'
#' @return `x`, invisibly.
#' @noRd
.assert_auto_container <- function(x) {
  if (
    !methods::is(x, "GlycomicSE") &&
      !methods::is(x, "GlycoproteomicSE")
  ) {
    cli::cli_abort(
      "Must inherit from class 'GlycomicSE' or 'GlycoproteomicSE'."
    )
  }
  invisible(x)
}

#' Extract the abundance matrix from a glyclean container
#'
#' @param x A supported glyclean container.
#'
#' @return A matrix.
#' @noRd
.get_expr_mat <- function(x) {
  .assert_glyclean_container(x)
  SummarizedExperiment::assay(x)
}

#' Extract sample information from a glyclean container
#'
#' @param x A supported glyclean container.
#'
#' @return Annotation columns.
#' @noRd
.get_sample_info <- function(x) {
  .assert_glyclean_container(x)
  tibble::as_tibble(SummarizedExperiment::colData(x))
}

#' Extract variable information from a glyclean container
#'
#' @param x A supported glyclean container.
#'
#' @return Annotation columns.
#' @noRd
.get_var_info <- function(x) {
  .assert_glyclean_container(x)
  tibble::as_tibble(SummarizedExperiment::rowData(x))
}

#' Extract the experiment type from a glyclean container
#'
#' Plain `SummarizedExperiment` objects are always treated as `"others"`.
#' Glyco experiment types require a validated `GlycomicSE` or `GlycoproteomicSE` subclass.
#'
#' @param x A supported glyclean container.
#'
#' @return The experiment type.
#' @noRd
.get_exp_type <- function(x) {
  .assert_glyclean_container(x)
  if (glyexp::is_glycomic_se(x)) {
    return("glycomics")
  }
  if (glyexp::is_glycoproteomic_se(x)) {
    return("glycoproteomics")
  }
  "others"
}

#' Require a glycoproteomics container
#'
#' Check that the input is a `GlycoproteomicSE`.
#'
#' @param x A supported glyclean container.
#' @param error_call The call to use in error messages.
#'
#' @return `x`, invisibly.
#' @noRd
.assert_glycoproteomics_container <- function(
  x,
  error_call = rlang::caller_call()
) {
  .assert_glyclean_container(x)

  if (glyexp::is_glycomic_se(x)) {
    cli::cli_abort(
      c(
        "The SummarizedExperiment subclass must be {.cls GlycoproteomicSE}.",
        "x" = "Got {.cls GlycomicSE}."
      ),
      call = error_call
    )
  }

  exp_type <- .get_exp_type(x)
  if (exp_type != "glycoproteomics") {
    cli::cli_abort(
      c(
        "The experiment type must be {.val glycoproteomics}.",
        "x" = "Got {.val {exp_type}}."
      ),
      call = error_call
    )
  }

  invisible(x)
}

#' Require a glycomics or glycoproteomics container
#'
#' @param x A supported glyclean container.
#' @param error_call The call to use in error messages.
#'
#' @return `x`, invisibly.
#' @noRd
.assert_aggregation_container <- function(
  x,
  error_call = rlang::caller_call()
) {
  .assert_glyclean_container(x)
  exp_type <- .get_exp_type(x)
  if (!exp_type %in% c("glycomics", "glycoproteomics")) {
    cli::cli_abort(
      c(
        "The experiment type must be {.val glycomics} or {.val glycoproteomics}.",
        "x" = "Got {.val {exp_type}}."
      ),
      call = error_call
    )
  }
  invisible(x)
}

#' Extract container metadata
#'
#' @param x A supported glyclean container.
#'
#' @return A metadata list.
#' @noRd
.get_container_metadata <- function(x) {
  .assert_glyclean_container(x)
  S4Vectors::metadata(x)
}

#' Rebuild a glyclean container with updated data
#'
#' @param x A supported glyclean container that supplies the output class.
#' @param expr_mat The new abundance matrix.
#' @param sample_info Sample annotations.
#' @param var_info Variable annotations.
#' @param metadata Container metadata.
#'
#' @return A container with the same class as `x`.
#' @noRd
.rebuild_container <- function(
  x,
  expr_mat = .get_expr_mat(x),
  sample_info = .get_sample_info(x),
  var_info = .get_var_info(x),
  metadata = .get_container_metadata(x)
) {
  .assert_glyclean_container(x)

  sample_info <- tibble::as_tibble(sample_info)
  var_info <- tibble::as_tibble(var_info)
  # SE axis identity belongs to the assay, never to annotation columns.
  sample_names <- colnames(expr_mat)
  variable_names <- rownames(expr_mat)

  col_data <- S4Vectors::DataFrame(sample_info, row.names = sample_names)
  row_data <- S4Vectors::DataFrame(var_info, row.names = variable_names)
  assay_name <- SummarizedExperiment::assayNames(x)[[1]]
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = stats::setNames(list(expr_mat), assay_name),
    rowData = row_data,
    colData = col_data,
    metadata = metadata
  )

  if (methods::is(x, "GlycomicSE")) {
    glyexp::as_glycomic_se(se)
  } else if (methods::is(x, "GlycoproteomicSE")) {
    glyexp::as_glycoproteomic_se(se)
  } else {
    se
  }
}

#' Subset a glyclean container
#'
#' @param x A supported glyclean container.
#' @param rows Variable indices or names.
#' @param cols Sample indices or names.
#'
#' @return A container with the same class as `x`.
#' @noRd
.subset_container <- function(x, rows = NULL, cols = NULL) {
  .assert_glyclean_container(x)
  if (is.null(rows)) {
    rows <- seq_len(nrow(x))
  }
  if (is.null(cols)) {
    cols <- seq_len(ncol(x))
  }
  x <- .ensure_scale_metadata(x)
  x[rows, cols, drop = FALSE]
}

#' Update an experiment expression matrix
#'
#' @param exp A `SummarizedExperiment` object.
#' @param matrix_func Function to apply to the expression matrix.
#' @param by Optional grouping specification.
#' @param ... Additional arguments passed to `matrix_func`.
#'
#' @return A modified `SummarizedExperiment` object.
#' @keywords internal
#' @noRd
.update_expr_mat <- function(exp, matrix_func, by = NULL, ...) {
  mat <- .apply_to_expr_mat(exp, matrix_func, by, ...)
  .rebuild_container(exp, expr_mat = mat)
}

.apply_to_expr_mat <- function(exp, matrix_func, by = NULL, ...) {
  .assert_glyclean_container(exp)

  expr_mat <- .get_expr_mat(exp)
  sample_info <- .get_sample_info(exp)

  # Resolve by parameter
  by_values <- .resolve_column_param(
    by,
    sample_info = sample_info,
    param_name = "by",
    n_samples = ncol(expr_mat),
    allow_null = TRUE
  )

  # Apply function with optional grouping
  .apply_by_groups(expr_mat, matrix_func, by_values, ...)
}
