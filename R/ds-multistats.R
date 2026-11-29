#' Tidy descriptive statistics
#'
#' Descriptive statistics for multiple variables.
#'
#' @param data A \code{tibble} or a \code{data.frame}.
#' @param ... Columns in \code{data}.
#'
#' @return A tibble.
#'
#' @examples
#' # all columns
#' ds_tidy_stats(wholesale_customers)
#'
#' # multiple columns
#' ds_tidy_stats(wholesale_customers, fresh, milk, grocery)
#'
#' @section Deprecated Functions:
#' \code{ds_multi_stats()} have been deprecated. Instead use \code{ds_tidy_stats()}.
#'
#' @export
#'
ds_tidy_stats <- function(data, ...) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)

  data <- as_ds_df(data)

  vars <- rlang::quos(...)

  if (length(vars) < 1) {
    is_num <- sapply(data, is.numeric)
    if (!any(is_num == TRUE)) {
      stop("Data has no continuous variables.", call. = FALSE)
    }
    data <- data[is_num]
  } else {
    data %<>%
      dplyr::select(!!! vars)
  }

  data %>%
    tidyr::gather(vars, values) %>%
    dplyr::group_by(vars) %>%
    dplyr::summarise_all(
      list(
        min       = ~ num_or_na(., min),
        max       = ~ num_or_na(., max),
        mean      = ~ num_or_na(., mean),
        t_mean    = ~ trimmed_mean(., na.rm = TRUE),
        median    = ~ median(., na.rm = TRUE),
        mode      = ds_mode,
        range     = ds_range,
        variance  = ~ var(., na.rm = TRUE),
        stdev     = ~ sd(., na.rm = TRUE),
        skew      = ds_skewness,
        kurtosis  = ds_kurtosis,
        coeff_var = ds_cvar,
        q1        = ~ quant1(., na.rm = TRUE),
        q3        = ~ quant3(., na.rm = TRUE),
        iqrange   = ~ IQR(., na.rm = TRUE)
      )
    )
}

#' @export
#' @rdname ds_tidy_stats
#' @usage NULL
#'
ds_multi_stats <- function(data, ...) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)
  .Deprecated("ds_tidy_stats()")
  ds_tidy_stats(data, ...)
}
