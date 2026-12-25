#' Tidy a(n) rms model object
#' 
#' Tidy summarizes information about the components of a model. A model component 
#' might be a single term in a regressions. Exactly what tidy considers to be a model 
#' component varies across models but is usually self-evident. If a model has several 
#' distinct types of components, you will need to specify which components to return.
#' 
#' This is a quick fix for addressing the lack of `rms`-compatibility with the `broom`
#' package, see [broom issue 30](https://github.com/tidymodels/broom/issues/30).
#'
#' @param x An rms model, e.g. [`rms::cph()`], [`rms::lrm()`]
#' @param .add_print_p_and_stat_values For estimating print values there is a workaround that
#'  relies on capturing output from the `print(x)` and is not considered safe.
#' @return A tibble::tibble() with columns:
#' - `term` The name of the regression term.
#' - `factor` The factor if the term is a character/factor term.
#' - `column_term` The full name as in the original input data
#' - `estimate`	The estimated value of the regression term.
#' - `conf.high`	Upper bound on the confidence interval for the estimate.c
#' - `conf.low`	Lower bound on the confidence interval for the estimate.
#' - `p.value` The two-sided p-value associated with the observed statistic.
#' - `statistic` The value of a statistic to use in a hypothesis that the regression term is non-zero.
#' - `std.error` The standard error of the regression term.
#'
#' @inheritParams broom::tidy.lm
#' @importFrom stringr str_replace
#' @importFrom broom tidy
#' @importFrom dplyr matches one_of
#' @export
#' @example inst/examples/tidy_rms_example.R
tidy.rms <- function(x,
                     conf.int = FALSE,
                     conf.level = 0.95,
                     exponentiate = FALSE,
                     ...,
                     .add_print_p_and_stat_values = getOption("Greg.tidy_add_p_and_stat_values", default = FALSE)) {
  coefs <- coef(x)
  vcov_info <- get_rms_vcov(x)
  se_diag <- sqrt(diag(vcov_info$vcov))
  if (!is.null(names(se_diag)) && !is.null(names(coefs))) {
    missing_terms <- setdiff(names(coefs), names(se_diag))
    if (!vcov_info$has_all_intercepts) {
      missing_terms <- setdiff(missing_terms, names(coefs)[seq_len(x$non.slopes)])
    }
    if (length(missing_terms)) {
      stop("No variance in vcov() for the coefficient(s): ",
           paste(missing_terms, collapse = ", "))
    }
    se_diag <- se_diag[names(coefs)]
  }
  base_data <- tibble(term = names(coefs),
                      estimate = coefs,
                      std.error = se_diag)
  if (conf.int) {
    if (inherits(x, c("lrm", "orm"))) {
      # Wald intervals. For orm, confint() does not cover all intercepts, and
      # rms >= 8 gives lrm fits the "glm" class, so confint() would dispatch to
      # the profile-likelihood confint.glm(), which fails on rms objects.
      alpha <- (1 - conf.level) / 2
      crit <- qnorm(c(alpha, 1 - alpha))
      base_data$conf.low <- base_data$estimate + base_data$std.error * crit[1]
      base_data$conf.high <- base_data$estimate + base_data$std.error * crit[2]
    } else {
      ci <- confint(x, level = conf.level)
      base_data$conf.low <- ci[,1]
      base_data$conf.high <- ci[,2]
    }
  }
  
  ret <- base_data |> 
    convert_value_to_term_and_factor(model_fit = x)
  
  if (.add_print_p_and_stat_values) {
    print_intercepts <- inherits(x, "orm") &&
      vcov_info$has_all_intercepts &&
      !length(attr(coefs, "intercepts"))
    print_tibble <- retrieve_rms_print_output_tibble(x, print_intercepts = print_intercepts) |>
      dplyr::rename(p.value = starts_with("Pr("))
    
    ret <- dplyr::left_join(ret,
                            print_tibble |> dplyr::select(term, column_term, factor, statistic, `p.value`),
                            by = c("term", "column_term", "factor"))
    
    if (nrow(ret) != nrow(base_data)) {
      stop("Failed to interpret rms-regression print output")
    }
  } else {
    ret <- mutate(ret,
                  p.value = NA_real_,
                  statistic = NA_real_)
  }
  
  
  if (exponentiate) {
    ret <- mutate(ret,
                  across(matches("^(estimate|conf\\.)"), exp))
  }
  
  if (conf.int) {
    return(ret |> 
             dplyr::select(term,
                           column_term,
                           factor,
                           estimate,
                           conf.low,
                           conf.high,
                           std.error,
                           `p.value`))
  }
  
  ret |> 
    dplyr::select(term,
                  column_term,
                  factor,
                  estimate,
                  std.error,
                  statistic,
                  `p.value`)
}

get_rms_vcov <- function(x) {
  if (!inherits(x, "orm")) {
    return(list(vcov = as.matrix(vcov(x)), has_all_intercepts = TRUE))
  }

  # orm's vcov() defaults to intercepts = "mid", returning only the middle intercept,
  # and sandwich-penalized fits return a Matrix::dgeMatrix where base::diag() fails.
  # A stored $var that only covers the middle intercept makes intercepts = "all" stop.
  n_coefs <- length(coef(x))
  mid_only <- length(x$var) && ncol(x$var) < n_coefs
  v <- as.matrix(if (mid_only) vcov(x) else vcov(x, intercepts = "all"))
  has_all_intercepts <- ncol(v) == n_coefs
  if (!has_all_intercepts) {
    warning("The model only stores the variance of the middle intercept, ",
            "the other intercepts get NA as std.error")
  }
  list(vcov = v, has_all_intercepts = has_all_intercepts)
}

wrap_unsafe_function <- function(ns, name) 
{
  f = getExportedValue(ns, name)
  wrapper = function(...) eval.parent(`[[<-`(match.call(), 
                                             1L, f))
  formals(wrapper) = formals(f)
  wrapper
}

utils::globalVariables(c("term", 
                         "column_term",
                         "factor",
                         "estimate",
                         "conf.low",
                         "conf.high",
                         "std.error",
                         "p.value",
                         "value",
                         "statistic",
                         # tidyselect fix
                         "where"))

convert_value_to_term_and_factor <- function(data, model_fit) {
  mf <- prModelFrame(model_fit)
  # orm names its intercepts "y>=...", which would match a variable called y
  intercepts <- if (inherits(model_fit, "orm")) {
    names(coef(model_fit))[seq_len(model_fit$non.slopes)]
  }
  mutate(data,
         column_term = if_else(str_detect(term, " * "),
                               term,
                               find_best_start_match(needle = term, haystack = colnames(mf) |> 
                                                       str_replace("[a-zA-Z]+\\(([^, ]+).+\\)", "\\1"))),
         column_term = if_else(term %in% intercepts, NA_character_, column_term),
         column_label = purrr::map_chr(column_term, \(t) if_else(is.null(Hmisc::label(mf[[t]])), t, Hmisc::label(mf[[t]]))),
         # Add the intercept if any
         column_label = if_else(row_number() == 1 & is.na(column_term), term, column_term),
         factor = mapply(column_term = column_term,
                         needle = term,
                         FUN = function(needle, column_term) {
                           haystack <- levels(mf[[column_term]])
                           if (is.null(haystack) && is.character(mf[[column_term]])) {
                             haystack <- unique(mf[[column_term]])
                           }
                           find_best_end_match(needle = needle,
                                               haystack = haystack)
                         }),
         # Catch splines and add them as a factor option
         factor = case_when(!is.na(factor) ~ factor,
                            !is.na(column_term) & column_term != term ~ substring(term, nchar(column_term) + 1),
                            TRUE ~ NA_character_),
         across(where(is.character), str_trim))
}

build_column_label_from_column_term <- function(data, model_fit) {
  mf <- prModelFrame(model_fit)
  get_label <- function(varname) {
    label <- Hmisc::label(mf[[varname]])
    
    if (is.null(label) || label == "") {
      return(varname)
    }
    return(label)
  }

  mutate(data,
         column_label = purrr::map_chr(column_term, get_label),
         across(where(is.character), str_trim))
}

find_best_start_match <- function(needle, haystack) {
  if (length(needle) > 1) {
    return(sapply(needle, find_best_start_match, haystack = haystack))
  }
  
  matches <- sapply(haystack, function(element) { 
    if (element == substr(needle, 1, nchar(element))) {
      return(nchar(element))
    }
    
    return(-1)
  })
  
  if (!length(matches[matches > 0])) {
    return(NA_character_)
  }
  
  which.max(matches) |> names()
}

find_best_end_match <- function(needle, haystack) {
  if (is.null(haystack)) {
    return(NA_character_)
  }
  
  if (length(needle) > 1) {
    return(sapply(needle, find_best_end_match, haystack = haystack))
  }
  
  matches <- sapply(haystack, function(element) { 
    if (nchar(needle) < nchar(element)) {
      return(-1)
    }
    
    if (element == substring(needle, nchar(needle) - nchar(element) + 1)) {
      return(nchar(element))
    }
    
    return(-1)
  })
  
  if (!length(matches[matches > 0])) {
    return(NA_character_)
  }
  
  which.max(matches) |> names()
}

# Not used - parts borrowed from https://stackoverflow.com/questions/47724189/extract-all-model-statistics-from-rms-fits
#' @importFrom dplyr everything
#' @importFrom tidyr separate
retrieve_rms_print_output_tibble <- function(x,
                                             precision = getOption("Greg.rms_print_value_precision", default = 6e1),
                                             print_intercepts = FALSE) {
  # remember old number formatting function
  # (which would round and transforms p-values to formats like "<0.01")
  old_format_np = rms::formatNP
  
  rcheckFix <- wrap_unsafe_function(ns = "utils", name = "assignInNamespace")
  # substitute it with a function which will print out as many digits as we want
  rcheckFix("formatNP", function(x, ...) formatC(x, format = "f", digits = precision), "rms")
  # remember old width setting
  old_width = options('width')$width
  # substitute it with a setting making sure the table will not wrap
  options(width = old_width + 4 * precision)
  
  on.exit({
    # restore original settings
    options(width = old_width)
    rcheckFix("formatNP", old_format_np, "rms")
  })
  
  # actually print the data and capture it
  print_out = capture.output(
    if (inherits(x, "orm")) {
      print(x, intercepts = print_intercepts)
    } else {
      print(x)
    }
  ) |>
    str_trim() |>
    purrr::discard(\(x) x == "")
  
  
  
  header <- grep("^Coef\\s+S\\.E\\.", print_out)
  header_elements <- c("estimates", "std.error", "statistic", "p.value")
  
  name_and_num_pattern <- glue("(.+)\\s+({num}\\s+{num}\\s+{num}\\s+{num})$",
                               num = "[-]{0,1}\\d[0-9.]{2,}")
  print_out[(header + 1):length(print_out)] |> 
    dplyr::as_tibble() |> 
    dplyr::mutate(term = str_replace(value, name_and_num_pattern, "\\1"),
                  value = str_replace(value, name_and_num_pattern, "\\2"),
                  across(c(term, value), str_trim)) |> 
    convert_value_to_term_and_factor(model_fit = x) |> 
    dplyr::select(everything() & !value, value) |> 
    tidyr::separate(col = value,
                    sep = "[ ]+",
                    into = header_elements) |> 
    dplyr::mutate(across(one_of(header_elements), as.numeric))
}