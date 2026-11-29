formatter_freq <- function(x) {
  return(format(as.character(x), width = 13, justify = "centre"))
}


formatter <- function(x) {
  return(format(as.character(x), width = 13, justify = "right"))
}

formatter_pct <- function(x) {
  return(format(round(x * 100, 2), nsmall = 2, width = 13, justify = "right"))
}

# Percentages displayed by the cross table print methods. They are computed
# from the integer counts rather than from the stored (rounded) proportions so
# that the printed values keep two decimal places of a percentage.
cross_print_pct <- function(twowaytable, obs, column_totals) {

  tab       <- as.matrix(twowaytable)
  rows      <- nrow(tab)
  cols      <- ncol(tab) - 2
  counts    <- matrix(as.numeric(tab[, seq_len(cols) + 1]), nrow = rows, ncol = cols)
  row_total <- as.numeric(tab[, cols + 2])
  col_total <- as.numeric(column_totals[seq_len(cols)])

  list(
    percent        = counts / obs,
    row_percent    = cbind(counts / row_total, row_total / obs),
    column_percent = sweep(counts, 2, col_total, "/"),
    percent_column = col_total / obs
  )
}

percent <- function(x, y) {
  out <- round((x / y) * 100, 2)
  return(out)
}


formata <- function(x, round, width, justify = "centre") {
  return(format(as.character(round(x, round)), width = width, justify = justify))
}

formatas <- function(x, round, width, justify = "centre") {
  return(format(x, width = width, justify = justify))
}

intervals <- function(data, bins, na.rm = TRUE) {

  if (length(data) == 0L) {
    stop("Cannot construct bin boundaries for empty data.", call. = FALSE)
  }

  lo <- min(data, na.rm = na.rm)
  hi <- max(data, na.rm = na.rm)

  if (!is.finite(lo) || !is.finite(hi)) {
    stop("Cannot construct bin boundaries for non-finite data.", call. = FALSE)
  }

  t <- (0:bins) / bins

  # `hi - lo` overflows for some finite ranges; the convex combination
  # `lo * (1 - t) + hi * t` stays representable for every finite lo and hi
  if (is.finite(hi - lo)) {
    boundary <- lo + (hi - lo) * t
  } else {
    boundary <- lo * (1 - t) + hi * t
  }

  boundary[1]                <- lo
  boundary[length(boundary)] <- hi

  if (any(!is.finite(boundary)) || any(diff(boundary) <= 0)) {
    stop("Cannot construct strictly increasing bin boundaries for the data range.",
         call. = FALSE)
  }

  boundary
}

freq <- function(data, bins, inta, closed = c("left", "right", "both")) {
  closed <- match.arg(closed)
  result <- numeric(bins)
  for (i in seq_len(bins)) {
    lo <- inta[i]
    hi <- inta[i + 1]
    result[i] <- switch(
      closed,
      left  = if (i < bins) sum(data >= lo & data < hi, na.rm = TRUE) else sum(data >= lo & data <= hi, na.rm = TRUE),
      right = if (i == 1) sum(data >= lo & data <= hi, na.rm = TRUE) else sum(data > lo & data <= hi, na.rm = TRUE),
      both  = sum(data >= lo & data <= hi, na.rm = TRUE)
    )
  }
  as.integer(result)
}

sort_pairs <- function(x) {
  index <- seq_along(x)
  keep  <- !is.na(x)
  ord   <- order(x[keep], index[keep])
  list(value = x[keep][ord], index = index[keep][ord])
}

div_by <- function(x) {
  1 / x
}

standardize <- function(x, avg, stdev, p) {
  ((x - avg) / stdev) ^ p
}


sums <- function(x, q) {
  avg    <- mean(x)
  stdev  <- sd(x)
  result <- sum(sapply(x, standardize, avg, stdev, q))
  return(result)
}

num_or_na <- function(x, fun) {
  x <- stats::na.omit(x)
  if (length(x) == 0L) {
    return(NA_real_)
  }
  fun(x)
}

# Representative grouping keys, in the order used by split(), are selected
# from the original grouping vector so that factor classes (including ordered
# factors) and the observed level order are retained.
group_key_vector <- function(gvar, key_labels) {
  gvar[match(key_labels, as.character(gvar))]
}

# A grouping column keeps its source name in tidy output unless that name is
# also a statistic column name, in which case `_group` is appended.
unique_group_name <- function(name, stat_names) {
  if (name %in% stat_names) {
    paste0(name, "_group")
  } else {
    name
  }
}

md_helper <- function(x, y) {
  abs(x - y)
}

#' Standard error of mean
#'
#' Returns the standard error of mean.
#'
#' @param x A numeric vector.
#'
#' @details Missing values are removed before computation and the number of
#'   non-missing observations is used. A vector with no non-missing
#'   observations returns \code{NA}.
#'
#' @examples
#' ds_std_error(wholesale_customers$fresh)
#'
#' @export
#'
ds_std_error <- function(x) {
  if (!is.numeric(x)) {
    stop("x must be a numeric vector.", call. = FALSE)
  }
  x <- stats::na.omit(x)
  if (length(x) == 0L) {
    return(NA_real_)
  }
  sd(x) / (length(x) ^ 0.5)
}

uss <- function(x, y) {
  (x - y) ^ 2
}

stat_uss <- function(x) {
  sum(x ^ 2)
}


formatl <- function(x) {
  return(format(format(x, nsmall = 2), width = 20, justify = "left"))
}

formatol <- function(x, w) {
  format(as.character(x), width = w, justify = "centre")
}


formatr <- function(x, w) {
  format(rounda(x), nsmall = 2, width = w, justify = "right")
}


formatc <- function(x, w) {
  if (is.numeric(x)) {
    ret <- format(as.character(round(x, 2)), width = w, justify = "centre")
  } else {
    ret <- format(as.character(x), width = w, justify = "centre")
  }
  return(ret)
}


formatnc <- function(x, w) {
  format(format(round(x, 2), nsmall = 2), width = w, justify = "centre")
}


fs <- function() {
  x <- rep("  ")
}

formats <- function() {
  x <- rep("    ")
}

format_gap <- function(w) {
  x <- rep("", w)
}

return_pos <- function(data, number) {
  out <- c()
  for (i in seq_len(length(data))) {
    if (data[i] == number) {
      out <- c(out, i)
    }
  }
  return(out)
}

row_pct <- function(mat, tot) {
  rows <- dim(mat)[1]
  l <- length(tot)
  result <- c()
  for (i in seq_len(rows)) {
    diva <- mat[i, ] / tot[i]
    result <- rbind(result, diva)
  }
  rownames(result) <- NULL
  return(result)
}

col_pct <- function(mat, tot) {
  cols <- dim(mat)[2]
  l <- length(tot)
  result <- c()
  for (i in seq_len(cols)) {
    diva <- mat[, i] / tot[i]
    result <- cbind(result, diva)
  }
  colnames(result) <- NULL
  return(result)
}

rounda <- function(x) {
  round(x, 2)
}

l <- function(x) {
  x <- as.character(x)
  k <- grep("\\$", x)
  if (length(k) == 1) {
    temp <- strsplit(x, "\\$")
    out <- temp[[1]][2]
  } else {
    out <- x
  }
  return(out)
}

fround <- function(x) {
  format(round(x, 2), nsmall = 2)
}

seqlp <- function(mean, sd, el) {
  if (el > 4) {
    lmin <- mean - (el * sd)
    lmax <- mean + (el * sd)
  } else {
    lmin <- mean - (4 * sd)
    lmax <- mean + (4 * sd)
  }

  seq(lmin, lmax, sd)
}


xmmp <- function(mean, sd, el) {
  if (el > 4) {
    xmin <- mean - (el * sd)
    xmax <- mean + (el * sd)
  } else {
    xmin <- mean - (4 * sd)
    xmax <- mean + (4 * sd)
  }

  c(xmin, xmax)
}

seql <- function(mean, sd) {
  lmin <- mean - (5 * sd)
  lmax <- mean + (5 * sd)
  seq(lmin, lmax, sd)
}

xmm <- function(mean, sd) {
  xmin <- mean - (5 * sd)
  xmax <- mean + (5 * sd)
  c(xmin, xmax)
}


seqln <- function(mean, sd) {
  lmin <- mean - 3 * sd
  lmax <- mean + 3 * sd
  seq(lmin, lmax, sd)
}


xmn <- function(mean, sd) {
  xmin <- mean - 3 * sd
  xmax <- mean + 3 * sd
  c(xmin, xmax)
}

trimmed_mean <- function(x, na.rm = FALSE) {
  if (na.rm) {
    x <- na.omit(x)
  }
  if (length(stats::na.omit(x)) == 0L) {
    return(NA_real_)
  }
  mean(x, trim = 0.05)
}

quant1 <- function(x, na.rm = FALSE) {
  if (na.rm) {
    x <- na.omit(x)
  }
  if (length(stats::na.omit(x)) == 0L) {
    return(NA_real_)
  }
  quantile(x, probs = 0.25)
}

quant3 <- function(x, na.rm = FALSE) {
  if (na.rm) {
    x <- na.omit(x)
  }
  if (length(stats::na.omit(x)) == 0L) {
    return(NA_real_)
  }
  quantile(x, probs = 0.75)
}

string_to_name <- function(x, index = 1) {
  rlang::sym(x$utility$varnames[index])
}

#' @importFrom utils packageVersion menu install.packages globalVariables
check_suggests <- function(pkg) {

  pkg_flag <- tryCatch(packageVersion(pkg), error = function(e) NA)

  if (is.na(pkg_flag)) {

    msg <- message(paste0('\n', pkg, ' must be installed for this functionality.'))

    if (interactive()) {
      message(msg, "\nWould you like to install it?")
      if (menu(c("Yes", "No")) == 1) {
        install.packages(pkg)
      } else {
        stop(msg, call. = FALSE)
      }
    } else {
      stop(msg, call. = FALSE)
    }
  }

}

check_df <- function(data) {
  data_name <- deparse(substitute(data))
  if (!is.data.frame(data)) {
    stop(paste0(data_name, ' must be a `data.frame` or `tibble`.'), call. = FALSE)
  }
}

# Validate tabular input and normalize it to a plain data.frame.
#
# data.table's `[` changes meaning depending on the calling namespace
# (cedta()): inside descriptr's namespace `dt[var]` currently falls back to
# `[.data.frame` only because data.table does not consider descriptr
# data.table-aware. Converting at the boundary makes `data[var]` and
# `data[c(...)]` always mean data-frame subsetting, independently of cedta().
as_ds_df <- function(data, arg = "data") {
  if (!is.data.frame(data)) {
    stop(paste0(arg, ' must be a `data.frame` or `tibble`.'), call. = FALSE)
  }
  if (inherits(data, "data.table")) {
    data <- as.data.frame(data)
  }
  data
}

check_numeric <- function(data, var, var_name) {

  vary      <- rlang::enquo(var)
  ndata     <- dplyr::pull(data, !! vary)
  var_class <- class(ndata)

  msg <- paste0(var_name, ' is not a continuous variable. The function expects an object of type `numeric` or `integer` but ', var_name, ' is of type `', var_class, '`.')
  if (!is.numeric(ndata)) {
    stop(msg, call. = FALSE)
  }
}

check_factor <- function(data, var, var_name) {

  vary      <- rlang::enquo(var)
  fdata     <- dplyr::pull(data, !! vary)
  var_class <- class(fdata)

  msg <- paste0(var_name, ' is not a categorical variable. The function expects an object of type `factor` but ', var_name, ' is of type `', var_class, '`.')
  if (!is.factor(fdata)) {
    stop(msg, call. = FALSE)
  }
}

check_numeric_cols <- function(data, vars) {

  for (nm in vars) {
    check_numeric(data, !! rlang::sym(nm), nm)
  }

}

as_categorical <- function(data) {

  dplyr::mutate(data, dplyr::across(dplyr::where(is.character), factor))

}

check_bins <- function(bins) {

  if (!is.numeric(bins) || length(bins) != 1L || is.na(bins) ||
      !is.finite(bins) || bins < 1 || bins != floor(bins)) {
    stop("bins must be a positive whole number.", call. = FALSE)
  }

}

ds_rule <- function(text = NULL) {
  con_wid  <- options()$width
  text_len <- nchar(text) + 2
  dash_len <- (con_wid - text_len) / 2
  cat(paste(rep("-", dash_len)), ' ', text, ' ',
      paste(rep("-", dash_len)), sep = "")
}

ds_num_cols <- function(data) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)
  is_num <- sapply(data, is.numeric)
  if (!any(is_num)) {
    stop("Data has no continuous variables.", call. = FALSE)
  }
  data[is_num]
}

ds_loc_prep <- function(data, vars = NULL, trim = 0.05, decimals = 2) {
  if (is_grouped(data)) data <- dplyr::ungroup(data)

  if (is.null(vars)) {
    varyable <- names(data)
  } else {
    varyable <- vars
  }

  measure <- data.frame(variable  = varyable,
                        n         = sapply(data, length),
                        missing   = sapply(data, function(x) sum(is.na(x))),
                        mean      = round(sapply(data, mean, na.rm = TRUE), decimals),
                        trim_mean = round(sapply(data, mean, trim, na.rm = TRUE), decimals),
                        median    = round(sapply(data, median, na.rm = TRUE), decimals),
                        mode      = round(sapply(data, ds_mode), decimals))

  result <- measure
  rownames(result) <- NULL
  return(result)
}

# grouped or rowwise tibbles keep their grouping columns in every select()
# and summarise per group; descriptr summarises whole columns, so drop the
# grouping before any computation
is_grouped <- function(data) {
  inherits(data, "grouped_df") || inherits(data, "rowwise_df")
}

# reshape selected columns to long format using collision-free temporary names
# so user columns named var, vars, or values are never dropped or overwritten
gather_columns <- function(data, key_name = "var") {
  tmp_names <- make.unique(c(names(data), ".ds_var", ".ds_val"))
  tmp_key   <- tmp_names[length(tmp_names) - 1L]
  tmp_val   <- tmp_names[length(tmp_names)]

  out <- tidyr::pivot_longer(
    data,
    cols      = dplyr::everything(),
    names_to  = tmp_key,
    values_to = tmp_val
  )
  names(out) <- c(key_name, "values")
  out
}
