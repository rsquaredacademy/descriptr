ds_freq_factor <- function(data, variable) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)

  data <- as_ds_df(data)
  var_name <- deparse(substitute(variable))
  varyable <- rlang::enquo(variable)
  check_factor(data, !! varyable, var_name)

  fdata <-
    data %>%
    dplyr::pull(!! varyable) %>%
    na.omit()

  var_name <-
    data %>%
    dplyr::select(!! varyable) %>%
    names()

  cq <-
    fdata %>%
    sort() %>%
    unique()

  result <-
    fdata %>%
    table() %>%
    as.vector()

  level_names <- levels(fdata)
  n_obs       <- length(dplyr::pull(data, !! varyable))
  len         <- length(result)
  cum         <- cumsum(result)
  per         <- percent(result, n_obs)
  cum_per     <- percent(cum, n_obs)

  ftable <- data.frame(
    Levels          = level_names,
    Frequency       = result,
    `Cum Frequency` = cum,
    Percent         = per,
    `Cum Percent`   = cum_per
  )

  na_count <-
    data %>%
    dplyr::pull(!! varyable) %>%
    is.na() %>%
    sum()

  if (na_count > 0) {
    na_data <- dplyr::pull(data, !! varyable)

    var_count <-
      na_data %>%
      table() %>%
      as.vector() %>%
      sum()

    na_freq <- n_obs - var_count
  } else {
    na_freq <- 0
  }

  utility <- list(varname  = var_name,
                  data     = data,
                  na_count = na_freq,
                  n        = n_obs)

  result <- list(
    ftable  = ftable,
    utility = utility
  )

  return(result)
}


plot_ds_freq_factor <- function(x, ...) {

  x_lab <-
    x %>%
    use_series(utility) %>%
    use_series(varname) %>%
    extract(1)

  k <-
    x %>%
    use_series(utility) %>%
    use_series(varname) %>%
    extract(1) %>%
    rlang::sym()

  p <-
    x %>%
    use_series(utility) %>%
    use_series(data) %>%
    dplyr::select(x = !! k) %>%
    ggplot() +
    geom_bar(aes(x = x), fill = "blue") +
    xlab(x_lab) + ylab("Count") +
    ggtitle(paste("Bar plot of", x_lab))

  return(p)

}
