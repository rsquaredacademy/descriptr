#' @title Multiple One & Two Way Tables
#' @description \code{ds_auto_freq_table} creates multiple one way tables by creating
#' a frequency table for each categorical variable in a data frame.
#' \code{ds_auto_cross_table} creates multiple two way tables by creating a cross
#' table for each unique pair of categorical variables in a data frame.
#' @param data A \code{data.frame} or \code{tibble}.
#' @param ... Column(s) in \code{data}.
#' @details \code{ds_auto_freq_table} is a extension of the \code{ds_freq_table}
#' function. It creates a frequency table for each categorical variable in the
#' dataframe. \code{ds_auto_cross_table} is a extension of the \code{ds_cross_table}
#' function. It creates a two way table for each unique pair of categorical
#' variables in the dataframe.
#' @section Deprecated Functions:
#' \code{ds_oway_tables()} and \code{ds_tway_tables()} have been deprecated.
#' Instead use \code{ds_auto_freq_table()} and \code{ds_auto_cross_table()}.
#' @examples
#' # frequency table for all categorical columns
#' ds_auto_freq_table(wholesale_customers)
#'
#' # frequency table for multiple columns
#' ds_auto_freq_table(wholesale_customers, channel, region)
#'
#' # cross table for all categorical columns
#' ds_auto_cross_table(wholesale_customers)
#'
#' # Spend bands are tertiles of total spend across the six categories.
#' wc <- dplyr::mutate(
#'     wholesale_customers,
#'     total_spend = fresh + milk + grocery + frozen + detergents_paper + delicassen,
#'     spend_band  = cut(
#'       total_spend,
#'       breaks = quantile(total_spend, c(0, 1 / 3, 2 / 3, 1)),
#'       include.lowest = TRUE,
#'       labels = c("low", "medium", "high")
#'     )
#'   )
#' ds_auto_cross_table(wc, channel, region, spend_band)
#'
#' @seealso \code{\link{ds_freq_table}} \code{\link{ds_cross_table}}
#' @export
#'
ds_auto_freq_table <- function(data, ...) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)

  data <- as_ds_df(data)
  data <- as_categorical(data)
  var <- rlang::quos(...)
  is_factor <- sapply(data, is.factor)

  if (length(var) < 1) {
    if (!any(is_factor == TRUE)) {
      stop("Data has no categorical variables.", call. = FALSE)
    }
    plot_data <- data[is_factor]
  } else {
    data %<>%
      dplyr::select(!!! var)
    is_factor <- sapply(data, is.factor)
    if (!any(is_factor == TRUE)) {
      stop("Data has no categorical variables.", call. = FALSE)
    }
    plot_data <- data[is_factor]
  }

  factor_var <- names(plot_data)
  n          <- length(factor_var)

  for (i in seq_len(n)) {
    k <- freq_table2(plot_data[i], factor_var[i])
    print(k)
  }

}



#' @rdname ds_auto_freq_table
#' @export
#'
ds_auto_cross_table <- function(data, ...) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)

  data <- as_ds_df(data)
  data <- as_categorical(data)
  var <- rlang::quos(...)
  is_factor <- sapply(data, is.factor)

  if (length(var) < 1) {
    plot_data <- data[is_factor]
  } else {
    data %<>%
      dplyr::select(!!! var)
    is_factor <- sapply(data, is.factor)
    plot_data <- data[is_factor]
  }

  n_cat <- ncol(plot_data)
  if (n_cat < 2) {
    stop(paste0("ds_auto_cross_table() needs at least 2 categorical variables; found ", n_cat, "."), call. = FALSE)
  }

  factor_var    <- names(plot_data)
  factor_start  <- combn(factor_var, 2)
  n             <- dim(factor_start)[2]

  cat(
    formatter("    Cell Contents\n"),
    "|---------------|\n",
    "|", formatter("Frequency"), "|\n",
    "|", formatter("Percent"), "|\n",
    "|", formatter("Row Pct"), "|\n",
    "|", formatter("Col Pct"), "|\n",
    "|---------------|\n\n"
  )

  for (i in seq_len(n)) {
    k <- cross_table2(plot_data[[factor_start[, i][1]]], plot_data[[factor_start[, i][2]]],
      factor_start[, i][1], factor_start[, i][2])
    print(k)
  }
}

#' @export
#' @rdname ds_auto_freq_table
#' @usage NULL
#'
ds_tway_tables <- function(data) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)
  .Deprecated("ds_auto_cross_table()")
  ds_auto_cross_table(data)
}

#' @export
#' @rdname ds_auto_freq_table
#' @usage NULL
#'
ds_oway_tables <- function(data) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)
  .Deprecated("ds_auto_freq_table()")
  ds_auto_freq_table(data)
}
