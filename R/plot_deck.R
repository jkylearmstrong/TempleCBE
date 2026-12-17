#' Standardized Presentation Deck and Summary Visualizations
#'
#' Presentation-ready plotting functions based on the Temple CBE executive summary
#' deck templates: Kaplan-Meier curves, longitudinal trajectories, group comparisons,
#' missing data quality audits, and contingency tables.
#'
#' @importFrom rlang .data
#' @keywords internal
#' @name plot_deck
NULL

#' Standardized Kaplan-Meier Survival Curve
#'
#' Renders a clean Kaplan-Meier curve using the Temple Cherry palette, with censor
#' marks, confidence ribbons, and percentage-formatted survival axis.
#'
#' @param data Data frame containing survival inputs.
#' @param time_col Character string naming the follow-up time column.
#' @param status_col Character string naming the event status column (1 = event, 0 = censored).
#' @param group_col Optional character string naming a stratification grouping column.
#' @param color Primary line/ribbon color (default: Temple Cherry \code{"#A41E35"}).
#' @param title Optional plot title.
#' @param caption Optional plot caption.
#' @param base_size Base font size (default: 13).
#' @param risk_table Logical. If `TRUE`, appends a number-at-risk table below the survival curve,
#'   with the same time axis and the same strata and colors as the curve ([ggsurvfit::add_risktable()]).
#'   Default `FALSE`.
#' @param p_value Logical. If `TRUE` and `group_col` is specified, displays the log-rank test p-value
#'   (the test of [survival::survdiff()], `rho = 0`, comparing all strata at once) inside the plot.
#'   Default `FALSE`. Asking for it without a `group_col`, or with a group that has a single level,
#'   gives a warning and no p-value.
#' @param pval Same as `p_value`; the short name used by other survival plotting packages
#'   (`survminer::ggsurvplot(pval = TRUE)`). If both are given, `pval` wins.
#' @param time_breaks Optional numeric vector of follow-up times. They become the x-axis breaks and,
#'   with `risk_table = TRUE`, the labeled columns of the number-at-risk table. Default `NULL` lets
#'   `ggsurvfit` choose.
#' @param start_col Optional name of an interval start column for counting-process (start, stop]
#'   data; `time_col` is then the interval stop time and the curve is fitted to
#'   `Surv(start, stop, status)`. With a `group_col` that changes within a subject, each interval
#'   counts in the group it belongs to (an extended Kaplan-Meier estimate), so the curves describe
#'   the hazard while in a group, not cohorts fixed at baseline. The log-rank test of
#'   [survival::survdiff()] does not accept such data; the p-value shown is the score (log-rank)
#'   test of the Cox model `Surv(start, stop, status) ~ group`, which treats intervals of one subject
#'   as independent given the group.
#' @return A ggplot2 object, or (with `risk_table = TRUE`) a `ggsurvfit` plot that draws the risk table
#'   under the curve when printed.
#' @export
#' @examples
#' lung2 <- transform(survival::lung, status = status - 1)
#' plot_survival_km(lung2, time_col = "time", status_col = "status", group_col = "sex")
plot_survival_km <- function(data,
                             time_col,
                             status_col,
                             group_col = NULL,
                             color = "#A41E35",
                             title = "Kaplan-Meier Survival Estimate",
                             caption = NULL,
                             base_size = 13,
                             risk_table = FALSE,
                             p_value = FALSE,
                             pval = p_value,
                             time_breaks = NULL,
                             start_col = NULL) {
  show_p <- isTRUE(pval)
  if (!is.null(time_breaks) &&
      (!is.numeric(time_breaks) || anyNA(time_breaks) || is.unsorted(time_breaks, strictly = TRUE))) {
    stop("`time_breaks` must be increasing numbers.", call. = FALSE)
  }
  if (!is.null(start_col) && !start_col %in% names(data)) {
    stop("`start_col` \"", start_col, "\" is not a column of `data`.", call. = FALSE)
  }
  lhs <- if (is.null(start_col)) {
    sprintf("survival::Surv(%s, %s)", time_col, status_col)
  } else {
    sprintf("survival::Surv(%s, %s, %s)", start_col, time_col, status_col)
  }
  surv_fmla <- stats::as.formula(paste(lhs, "~", if (is.null(group_col)) "1" else group_col))

  fit <- ggsurvfit::survfit2(surv_fmla, data = data)

  p <- if (!is.null(group_col)) {
    ggsurvfit::ggsurvfit(fit, linewidth = 1) +
      ggsurvfit::add_confidence_interval(alpha = 0.15)
  } else {
    ggsurvfit::ggsurvfit(fit, color = color, linewidth = 1) +
      ggsurvfit::add_confidence_interval(fill = color, alpha = 0.15)
  }

  p <- p +
    ggsurvfit::add_censor_mark(size = 2) +
    ggplot2::scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
    theme_cbe_deck(base_size = base_size) +
    ggplot2::labs(
      title = title,
      x = "Follow-up Time",
      y = "Survival Probability",
      caption = caption
    )

  if (show_p) {
    n_groups <- length(fit$strata)
    if (n_groups < 2L) {
      warning("A log-rank p-value needs `group_col` with at least two groups; none is shown.", call. = FALSE)
    } else if (is.null(start_col)) {
      # "annotation" keeps the caption free for the user's own text
      p <- p + ggsurvfit::add_pvalue(location = "annotation")
    } else {
      sc <- summary(survival::coxph(surv_fmla, data = data))$sctest[["pvalue"]]
      p <- p + ggplot2::annotate(
        "text", x = Inf, y = Inf, hjust = 1.1, vjust = 1.5, size = base_size / 3.2,
        label = if (sc < 0.001) "p < 0.001" else paste0("p = ", formatC(sc, format = "f", digits = 3))
      )
    }
  }

  if (!is.null(time_breaks)) {
    p <- p + ggplot2::scale_x_continuous(breaks = time_breaks)
  }
  if (isTRUE(risk_table)) {
    p <- p + if (is.null(time_breaks)) ggsurvfit::add_risktable() else ggsurvfit::add_risktable(times = time_breaks)
  }

  p
}

#' Longitudinal Biomarker Trajectories by Cohort / Outcome
#'
#' Plots mean trajectory over time with standard error bars, stratified by outcome
#' or treatment cohort (e.g. Survived vs. Died), supporting arbitrary color scales.
#'
#' @param data Long-format data frame containing longitudinal measurements.
#' @param value_col Character name of measurement column.
#' @param time_col Character name of time point column.
#' @param group_col Character name of cohort/grouping column.
#' @param facet_col Optional character name of domain or biomarker column to facet wrap.
#' @param colors Named or unnamed character vector of colors matching group levels,
#'   or `NULL` to use default CBE palette. Defaults to \code{c(Survived = "#6F6F6F", Died = "#A41E35")}.
#'   When `colors` is left at its default and the data's groups are not Survived/Died, the CBE palette
#'   is used instead of failing, so any grouping works without extra arguments.
#' @param base_size Base font size (default: 12).
#' @param palette Optional colors for the groups, used instead of `colors`. A **named** vector must
#'   name every group (extra names are ignored), so a group keeps its color whichever subset of
#'   groups is plotted. An **unnamed** vector is assigned to the groups in level order and must be at
#'   least as long as the number of groups. Anything short of that is an error, not a recycled color.
#' @param group_levels Optional character vector giving the groups and their order (legend and
#'   color assignment). Every group in the data must be listed; list the levels in the order you
#'   want. By default a factor keeps its levels (unused ones are dropped) and other columns are sorted.
#'   Use this for multiclass phenotypes, tertiles (`c("T1", "T2", "T3")`) or cluster labels.
#' @param ribbon_type How the spread around the central line is drawn: `"se"` (default; error bars of
#'   the standard error of the mean, as before), `"quantile"` (a ribbon between the empirical
#'   `quantile_probs` of the values at each time point) or `"iqr"` (a ribbon from the 25th to the 75th
#'   percentile). Quantiles use [stats::quantile()] type 7. A time point with one value has no spread.
#' @param quantile_probs Two probabilities (lower, upper) for `ribbon_type = "quantile"`; default
#'   `c(0.025, 0.975)`.
#' @param central_tendency `"mean"` (default) or `"median"`, the line and points. With `ribbon_type = "se"`
#'   the error bars are centred on the line, so with `"median"` they are median plus or minus the standard
#'   error of the mean; prefer a quantile ribbon with the median.
#' @return A ggplot2 object.
#' @export
#' @examples
#' df <- data.frame(
#'   time = rep(1:4, each = 4),
#'   group = rep(c("Survived", "Died"), each = 2, times = 4),
#'   value = c(1.0, 1.1, 1.2, 1.4, 1.1, 1.0, 1.5, 1.7,
#'             1.2, 1.1, 1.8, 2.0, 1.1, 1.2, 2.1, 2.3)
#' )
#' plot_dynamic_trajectory(df, value_col = "value", time_col = "time", group_col = "group")
plot_dynamic_trajectory <- function(data,
                                    value_col,
                                    time_col,
                                    group_col,
                                    facet_col = NULL,
                                    colors = c(Survived = "#6F6F6F", Died = "#A41E35"),
                                    base_size = 12,
                                    palette = NULL,
                                    group_levels = NULL,
                                    ribbon_type = c("se", "quantile", "iqr"),
                                    quantile_probs = c(0.025, 0.975),
                                    central_tendency = c("mean", "median")) {
  ribbon_type <- match.arg(ribbon_type)
  central_tendency <- match.arg(central_tendency)
  if (ribbon_type == "quantile" &&
      (!is.numeric(quantile_probs) || length(quantile_probs) != 2L || anyNA(quantile_probs) ||
       any(quantile_probs < 0 | quantile_probs > 1) || quantile_probs[1] >= quantile_probs[2])) {
    stop("`quantile_probs` must be two probabilities, lower then upper, between 0 and 1.", call. = FALSE)
  }
  colors_given <- !missing(colors)
  if (!group_col %in% names(data)) {
    stop("`group_col` \"", group_col, "\" is not a column of `data`.", call. = FALSE)
  }
  present <- unique(as.character(stats::na.omit(data[[group_col]])))
  if (!is.null(group_levels)) {
    group_levels <- as.character(group_levels)
    if (anyDuplicated(group_levels)) stop("`group_levels` has duplicates.", call. = FALSE)
    absent <- setdiff(present, group_levels)
    if (length(absent)) {
      stop("`group_levels` does not list group(s) in the data: ", paste(absent, collapse = ", "), ".", call. = FALSE)
    }
    lvls <- group_levels
  } else if (is.factor(data[[group_col]])) {
    lvls <- levels(data[[group_col]])[levels(data[[group_col]]) %in% present]
  } else {
    lvls <- as.character(sort(unique(stats::na.omit(data[[group_col]]))))
  }
  data[[group_col]] <- factor(as.character(data[[group_col]]), levels = lvls)

  grouping_vars <- c(time_col, group_col)
  if (!is.null(facet_col)) grouping_vars <- c(facet_col, grouping_vars)

  summary_df <- data |>
    dplyr::filter(!is.na(.data[[value_col]])) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grouping_vars))) |>
    dplyr::summarise(
      n = dplyr::n(),
      center = if (central_tendency == "median") stats::median(.data[[value_col]]) else mean(.data[[value_col]]),
      mean = mean(.data[[value_col]], na.rm = TRUE),
      se = stats::sd(.data[[value_col]], na.rm = TRUE) / sqrt(n),
      lo = if (ribbon_type == "quantile") {
        stats::quantile(.data[[value_col]], quantile_probs[1], names = FALSE)
      } else if (ribbon_type == "iqr") {
        stats::quantile(.data[[value_col]], 0.25, names = FALSE)
      } else {
        NA_real_
      },
      hi = if (ribbon_type == "quantile") {
        stats::quantile(.data[[value_col]], quantile_probs[2], names = FALSE)
      } else if (ribbon_type == "iqr") {
        stats::quantile(.data[[value_col]], 0.75, names = FALSE)
      } else {
        NA_real_
      },
      .groups = "drop"
    )
  if (ribbon_type == "se") {
    summary_df$lo <- summary_df$center - summary_df$se
    summary_df$hi <- summary_df$center + summary_df$se
  }

  p <- ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = .data[[time_col]],
      y = .data$center,
      color = .data[[group_col]],
      group = .data[[group_col]]
    )
  ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50")
  if (ribbon_type == "se") {
    p <- p +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::geom_point(size = 2) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$lo, ymax = .data$hi), width = 3)
  } else {
    p <- p +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = .data$lo, ymax = .data$hi, fill = .data[[group_col]]),
        alpha = 0.2, color = NA
      ) +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::geom_point(size = 2)
  }
  p <- p + theme_cbe_deck(base_size = base_size)

  chosen <- if (!is.null(palette)) palette else if (colors_given) colors else {
    # the Survived/Died default only fits those two groups
    if (all(lvls %in% names(colors))) colors else NULL
  }
  if (is.null(chosen)) {
    pal <- unname(cbe_palette)
    if (length(lvls) > length(pal)) {
      stop("There are ", length(lvls), " groups but the CBE palette has ", length(pal),
           " colors; give `palette`.", call. = FALSE)
    }
    pal_values <- stats::setNames(pal[seq_along(lvls)], lvls)
    p <- p + ggplot2::scale_color_manual(values = pal_values, drop = FALSE)
    if (ribbon_type != "se") p <- p + ggplot2::scale_fill_manual(values = pal_values, drop = FALSE, guide = "none")
  } else {
    if (is.null(names(chosen))) {
      if (length(chosen) < length(lvls)) {
        stop("`", if (!is.null(palette)) "palette" else "colors", "` has ", length(chosen),
             " colors for ", length(lvls), " groups.", call. = FALSE)
      }
      names(chosen) <- lvls[seq_along(chosen)]
    }
    miss <- setdiff(lvls, names(chosen))
    if (length(miss)) {
      stop("`", if (!is.null(palette)) "palette" else "colors", "` has no color for group(s): ",
           paste(miss, collapse = ", "), ".", call. = FALSE)
    }
    p <- p + ggplot2::scale_color_manual(values = chosen[lvls], drop = FALSE)
    if (ribbon_type != "se") p <- p + ggplot2::scale_fill_manual(values = chosen[lvls], drop = FALSE, guide = "none")
  }

  p <- p +
    ggplot2::labs(
      x = "Protocol Time",
      y = switch(ribbon_type,
        se = if (central_tendency == "mean") "Mean Index Value (\u00b1 SE)" else "Median Index Value (\u00b1 SE of the mean)",
        quantile = sprintf("%s Index Value (%s%%\u2013%s%% interval)", tools::toTitleCase(central_tendency),
                           format(100 * quantile_probs[1]), format(100 * quantile_probs[2])),
        iqr = sprintf("%s Index Value (IQR)", tools::toTitleCase(central_tendency))
      ),
      color = NULL
    )

  if (!is.null(facet_col)) {
    p <- p + ggplot2::facet_wrap(stats::as.formula(paste0("~", facet_col)), scales = "free_y")
  }

  p
}

#' Group Comparison Bar Chart with Standard Errors
#'
#' Faceted bar chart comparing biomarker means and standard errors across groups.
#'
#' @param data Data frame containing summary means and standard errors (or raw data).
#' @param value_col Column containing index values or means.
#' @param group_col Cohort/outcome grouping column (e.g. "outcome_label").
#' @param facet_col Column to facet wrap across (e.g. "index_label").
#' @param se_col Optional standard error column. If NULL, calculated automatically.
#' @param colors Named color vector (default: \code{c(Survived = "#6F6F6F", Died = "#A41E35")}).
#' @param base_size Base font size (default: 13).
#' @return A ggplot2 object.
#' @export
#' @examples
#' df <- data.frame(
#'   group = c("Survived", "Survived", "Died", "Died"),
#'   value = c(1.2, 1.4, 2.1, 2.5)
#' )
#' plot_group_comparison(df, value_col = "value", group_col = "group")
plot_group_comparison <- function(data,
                                  value_col,
                                  group_col,
                                  facet_col = NULL,
                                  se_col = NULL,
                                  colors = c(Survived = "#6F6F6F", Died = "#A41E35"),
                                  base_size = 13) {
  df <- data
  if (is.null(se_col) || !se_col %in% names(df)) {
    group_vars <- group_col
    if (!is.null(facet_col)) group_vars <- c(facet_col, group_vars)

    df <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
      dplyr::summarise(
        n = dplyr::n(),
        mean = mean(.data[[value_col]], na.rm = TRUE),
        se = stats::sd(.data[[value_col]], na.rm = TRUE) / sqrt(n),
        .groups = "drop"
      )
    val_var <- "mean"
    err_var <- "se"
  } else {
    val_var <- value_col
    err_var <- se_col
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[group_col]], y = .data[[val_var]], fill = .data[[group_col]])) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data[[val_var]] - .data[[err_var]], ymax = .data[[val_var]] + .data[[err_var]]), width = 0.2) +
    ggplot2::geom_hline(yintercept = 0, color = "grey40") +
    ggplot2::scale_fill_manual(values = colors) +
    ggplot2::guides(fill = "none") +
    theme_cbe_deck(base_size = base_size) +
    ggplot2::labs(
      x = NULL,
      y = "Mean Index Value (\u00b1 SE)"
    )

  if (!is.null(facet_col)) {
    p <- p + ggplot2::facet_wrap(stats::as.formula(paste0("~", facet_col)), scales = "free_y")
  }

  p
}

#' Missing Data Audit Plot
#'
#' Generates dodged percentage bar charts comparing data completeness across modalities.
#'
#' @param data Data frame with columns: \code{parameter}, \code{pct} (fraction missing), \code{method}.
#' @param base_size Base font size (default: 13).
#' @return A ggplot2 object.
#' @export
#' @examples
#' df <- data.frame(
#'   parameter = c("pH", "pH", "Lactate", "Lactate"),
#'   pct = c(0.05, 0.12, 0.08, 0.20),
#'   method = c("OSM3/Spin", "ABL", "OSM3/Spin", "ABL")
#' )
#' plot_missingness(df)
plot_missingness <- function(data,
                             base_size = 13) {
  p <- ggplot2::ggplot(data, ggplot2::aes(x = .data$parameter, y = .data$pct, fill = .data$method)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
    ggplot2::geom_text(
      ggplot2::aes(label = fmt_pct(.data$pct)),
      position = ggplot2::position_dodge(width = 0.75),
      vjust = -0.4,
      size = 4
    ) +
    ggplot2::scale_fill_manual(values = c("OSM3/Spin" = "#6F6F6F", "ABL" = "#A41E35")) +
    ggplot2::scale_y_continuous(limits = c(0, 1.05), labels = scales::percent) +
    theme_cbe_deck(base_size = base_size) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank()) +
    ggplot2::labs(
      x = NULL,
      y = "Percent Missing",
      fill = NULL
    )
  p
}

#' Formatted 2x2 Contingency Table with Exact Test
#'
#' Builds an institutional 2x2 contingency table with row counts, row percentages,
#' marginal totals, odds ratio estimates, confidence intervals, and exact test p-values.
#' If any cell count is zero, it automatically defaults to the mid-p version of
#' Central Fisher's exact test (\code{midp = TRUE}).
#'
#' @param data Data frame containing the categorical variables.
#' @param row_var Character name of the row variable.
#' @param col_var Character name of the column variable.
#' @param row_label Optional display label for the row variable.
#' @param col_label Optional display label for the column variable.
#' @param midp Logical or \code{NULL} (default). If \code{NULL}, defaults to
#'   \code{TRUE} when any cell in the 2x2 table is zero, and \code{FALSE} otherwise.
#' @param conf.level Confidence level for the odds ratio confidence interval (default 0.95).
#' @return A list containing:
#'   \item{table}{Tibble with formatted cells and marginal totals.}
#'   \item{p_value}{Exact test p-value.}
#'   \item{estimate}{Estimated odds ratio.}
#'   \item{conf.int}{Confidence interval for the odds ratio.}
#'   \item{method}{Test method name.}
#'   \item{midp}{Logical indicating whether mid-p adjustment was used.}
#'   \item{has_zero}{Logical indicating whether any table cell had zero count.}
#'   \item{note}{Formatted institutional table note.}
#' @export
#' @examples
#' table_two_by_two(mtcars, row_var = "am", col_var = "vs")
table_two_by_two <- function(data, row_var, col_var, row_label = row_var, col_label = col_var,
                             midp = NULL, conf.level = 0.95) {
  d <- data |> dplyr::filter(!is.na(.data[[row_var]]), !is.na(.data[[col_var]]))
  tab <- table(d[[row_var]], d[[col_var]])
  n <- sum(tab)
  n_excluded <- nrow(data) - n

  cells <- matrix(sprintf("%d (%s)", tab, fmt_pct(prop.table(tab, 1), 0)), nrow = nrow(tab))
  body <- tibble::tibble(
    !!row_label := rownames(tab),
    !!!stats::setNames(as.list(as.data.frame(cells)), colnames(tab)),
    Total = as.character(rowSums(tab))
  )
  total_row <- tibble::tibble(
    !!row_label := "Total",
    !!!stats::setNames(as.list(sprintf("%d (%s)", colSums(tab), fmt_pct(colSums(tab) / n, 0))), colnames(tab)),
    Total = as.character(n)
  )

  dims <- dim(tab)
  is_2x2 <- identical(as.integer(dims), c(2L, 2L))
  has_zero <- any(tab == 0L)
  use_midp <- if (is.null(midp)) has_zero else isTRUE(midp)

  if (is_2x2) {
    tst <- exact2x2::exact2x2(tab, midp = use_midp, conf.level = conf.level)
    p_val <- unname(tst$p.value)
    est <- unname(tst$estimate)
    ci <- tst$conf.int
    method_desc <- if (use_midp) {
      if (has_zero) "Central Fisher's exact test (mid-p, zero-cell detected)" else "Central Fisher's exact test (mid-p)"
    } else {
      "Fisher's exact test"
    }
  } else {
    tst <- stats::fisher.test(tab, conf.level = conf.level)
    p_val <- unname(tst$p.value)
    est <- if (!is.null(tst$estimate)) unname(tst$estimate) else NA_real_
    ci <- if (!is.null(tst$conf.int)) tst$conf.int else c(NA_real_, NA_real_)
    method_desc <- "Fisher's exact test"
  }

  list(
    table = dplyr::bind_rows(body, total_row),
    p_value = p_val,
    estimate = est,
    conf.int = ci,
    method = method_desc,
    midp = use_midp,
    has_zero = has_zero,
    note = sprintf(
      "n = %d%s. Cells are n (row %%). %s, %s (unadjusted).",
      n,
      if (n_excluded > 0) sprintf(" (%d excluded for missingness)", n_excluded) else "",
      method_desc,
      fmt_p(p_val)
    )
  )
}


utils::globalVariables(c(
  "se", "parameter", "pct", "method", "time", "estimate", "conf.low", "conf.high"
))

