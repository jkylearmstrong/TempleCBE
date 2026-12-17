#' Univariable Kaplan-Meier and Cox Screening Engine
#'
#' Pairs a univariable [cox_single()] Cox proportional hazards fit with the
#' matching Kaplan-Meier stratified survival curve for the same predictor, so both
#' are produced from a single call without refitting the Cox model twice.
#'
#' @name km_single
NULL

#' Analyze a Single Predictor with Kaplan-Meier and Cox Proportional Hazards
#'
#' @param data A data frame containing survival data and the candidate feature.
#' @param outcome Character string naming the Surv object or outcome column in \code{data}
#'   (e.g., \code{"outcome"} or \code{"Surv(survival_time, status)"}).
#' @param feature Character string naming the candidate predictor column in \code{data}.
#'   Factor (or coercible) predictors are used directly as Kaplan-Meier strata; numeric
#'   predictors are binned into quartiles for the Kaplan-Meier strata (matching
#'   [plot_cox_survival()]'s convention), while the Cox side treats them as continuous.
#' @param conf_level Numeric confidence level (default: 0.95).
#' @return An object of class \code{cbe_km} containing:
#'   \itemize{
#'     \item \code{cox}: The \code{cbe_cox} object from [cox_single()].
#'     \item \code{km_fit}: The \code{survival::survfit} object for the Kaplan-Meier curve.
#'     \item \code{km_tidy}: \code{broom::tidy()} table of \code{km_fit}.
#'     \item \code{direction}: \code{"increases"} or \code{"decreases"}, pulled from the
#'       unrounded Cox hazard ratio (not the table's HR rounded to 2 decimals).
#'     \item \code{summary}: One-row-per-stratum tidy summary combining Cox hazard ratios and
#'       Kaplan-Meier median survival. For a numeric predictor the Cox side is a
#'       single continuous HR, labelled as such (`HR_continuous`); it is the same
#'       value on every stratum row, not a per-stratum HR.
#'     \item \code{feature}: Feature name string.
#'     \item \code{var_label}: Human-readable variable label.
#'   }
#' @seealso [cox_single()], [plot_cox_survival()]
#' @export
#' @examples
#' df <- transform(survival::lung, outcome = survival::Surv(time, status))
#' km_single(df, feature = "age")
km_single <- function(data, outcome = "outcome", feature, conf_level = 0.95) {
  cox <- cox_single(data, outcome = outcome, feature = feature, conf_level = conf_level)

  col_vals <- data[[feature]]
  if (cox$is_numeric) {
    strata_data <- data
    strata_data$.cbe_km_strata <- dplyr::ntile(col_vals, 4)
    strata_data <- strata_data |>
      dplyr::group_by(.data$.cbe_km_strata) |>
      dplyr::mutate(
        .cbe_km_strata_label = sprintf(
          "[%s \u2013 %s]",
          fmt_num(min(.data[[feature]], na.rm = TRUE), 1),
          fmt_num(max(.data[[feature]], na.rm = TRUE), 1)
        )
      ) |>
      dplyr::ungroup()
    strata_col <- ".cbe_km_strata_label"
  } else {
    strata_data <- data
    strata_col <- feature
  }

  surv_fmla <- stats::as.formula(sprintf("%s ~ %s", outcome, strata_col))
  km_fit <- survival::survfit(surv_fmla, data = strata_data)
  km_tidy <- broom::tidy(km_fit)

  # Direction from the unrounded estimate: the table HR is rounded to 2 dp,
  # so a true HR of 1.004 shows as 1.00 and would read as "decreases".
  hr_val <- tryCatch(
    unname(exp(stats::coef(cox$model)[1])),
    error = function(e) NA_real_
  )
  if (length(hr_val) == 0L || is.na(hr_val)) {
    hr_val <- if (cox$is_numeric) cox$table$HR[1] else cox$table$HR[cox$table$Role == "Comparison"][1]
  }
  # NA when the Cox model has no estimate for the feature (see cox_single())
  direction <- if (length(hr_val) == 0L || is.na(hr_val)) {
    NA_character_
  } else if (hr_val > 1) {
    "increases"
  } else {
    "decreases"
  }

  km_raw_tab <- tryCatch(summary(km_fit)$table, error = function(e) NULL)
  km_strata_labels <- if (!is.null(km_fit$strata)) sub("^.*=", "", names(km_fit$strata)) else strata_col
  km_median <- if (!is.null(km_raw_tab)) {
    if (is.matrix(km_raw_tab)) {
      if ("median" %in% colnames(km_raw_tab)) unname(km_raw_tab[, "median"]) else rep(NA_real_, nrow(km_raw_tab))
    } else if ("median" %in% names(km_raw_tab)) {
      unname(km_raw_tab["median"])
    } else {
      rep(NA_real_, length(km_strata_labels))
    }
  } else {
    rep(NA_real_, length(km_strata_labels))
  }

  km_summary <- tibble::tibble(Level = km_strata_labels, km_median_time = km_median)

  ci_col <- grep("% CI$", names(cox$table), value = TRUE)[1]
  if (is.na(ci_col)) ci_col <- "95% CI"

  summary_tbl <- if (cox$is_numeric) {
    cont <- cox$table[rep(1, nrow(km_summary)), c("Variable", "HR", ci_col, "p.value")]
    # The Cox HR for a numeric predictor is one continuous (per-1-unit) HR,
    # not a per-stratum HR: label it as such so the repeated value on every
    # stratum row is not read as a stratum-specific estimate.
    names(cont)[names(cont) == "HR"] <- "HR_continuous"
    names(cont)[names(cont) == ci_col] <- paste0(ci_col, " (continuous)")
    names(cont)[names(cont) == "p.value"] <- "p.value (continuous)"
    dplyr::bind_cols(km_summary, cont)
  } else {
    dplyr::left_join(km_summary, cox$table, by = "Level")
  }

  structure(
    list(
      cox       = cox,
      km_fit    = km_fit,
      km_tidy   = km_tidy,
      direction = direction,
      summary   = summary_tbl,
      feature   = feature,
      var_label = cox$var_label
    ),
    class = "cbe_km"
  )
}

#' Print Method for cbe_km Object
#'
#' @param x Object of class \code{cbe_km}
#' @inheritParams print.cbe_cox
#' @return Invisibly returns the input \code{x} object.
#' @export
#' @examples
#' df <- transform(survival::lung, outcome = survival::Surv(time, status))
#' print(km_single(df, feature = "age"))
print.cbe_km <- function(x, ...) {
  cat("=======================================================\n")
  cat(sprintf("Kaplan-Meier & Cox PH Summary for: %s (%s)\n", x$var_label, x$feature))
  cat("=======================================================\n\n")
  if (is.na(x$direction)) {
    cat(sprintf("The direction of the association with %s could not be estimated.\n\n", x$var_label))
  } else {
    cat(sprintf("The risk of the event %s with %s.\n\n", x$direction, x$var_label))
  }
  cat("Cox Coefficients:\n")
  print(x$cox$table)
  cat("\nKaplan-Meier Curve:\n")
  print(x$km_fit)
  invisible(x)
}

utils::globalVariables(c(".cbe_km_strata"))
