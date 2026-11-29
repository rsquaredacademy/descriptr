# One object per input shape for the input-type tests (#166). Every object has
# the same columns; `wholesale_customers` supplies one numeric (`fresh`) and
# two categorical (`channel`, `region`) columns.

input_frame    <- function() wholesale_customers
input_tibble   <- function() tibble::as_tibble(wholesale_customers)
input_grouped  <- function() dplyr::group_by(input_tibble(), channel)
input_num_vec  <- function() wholesale_customers$fresh
input_fact_vec <- function() wholesale_customers$channel
input_char_vec <- function() as.character(wholesale_customers$channel)

input_data_table <- function() {
  testthat::skip_if_not_installed("data.table")
  data.table::as.data.table(wholesale_customers)
}
