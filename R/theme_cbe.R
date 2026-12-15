#' Temple University CBE ggplot2 Themes, Palettes, and Formatters
#'
#' Consistent institutional branding and clean publication/presentation
#' styling for Temple University Center for Biostatistics & Epidemiology.
#'
#' @name theme_cbe
NULL

#' Temple CBE Color Palette
#'
#' Official and complementary colors for CBE publications and slide decks.
#'
#' @format An object of class \code{character} of length 7.
#' @return A named character vector of 7 hex color codes.
#' @keywords datasets
#' @export
cbe_palette <- c(
  cherry       = "#A41E35", # Temple Cherry
  neutral_grey = "#6F6F6F", # Neutral Grey
  dark_grey    = "#2B2B2B",
  light_grey   = "#D9D9D9",
  sand         = "#C2B280",
  blue_grey    = "#4A6572",
  accent_gold  = "#D4AF37"
)

#' CBE ggplot2 Theme for Manuscripts & Reports
#'
#' A minimal, publication-ready ggplot2 theme with clean gridlines and bold strip text.
#'
#' @param base_size Base font size (default: 11)
#' @param base_family Base font family (default: "")
#' @return A ggplot2 theme object
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() +
#'   theme_cbe()
theme_cbe <- function(base_size = 11, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold", hjust = 0),
      plot.subtitle = ggplot2::element_text(color = "grey30", hjust = 0),
      plot.caption = ggplot2::element_text(hjust = 0, color = "grey30", size = ggplot2::rel(0.85))
    )
}

#' CBE ggplot2 Theme for Presentation Decks
#'
#' Optimized for slides (PowerPoint/Keynote) with larger typography and bottom legend.
#'
#' @param base_size Base font size (default: 14)
#' @return A ggplot2 theme object
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() +
#'   theme_cbe_deck()
theme_cbe_deck <- function(base_size = 14) {
  theme_cbe(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      plot.caption = ggplot2::element_text(hjust = 0, color = "grey30", size = ggplot2::rel(0.8)),
      legend.position = "bottom"
    )
}

#' CBE ggplot2 Theme for Survival Analysis Visualizations
#'
#' A variant of \code{theme_cbe()} tuned for Cox model and Kaplan-Meier plots
#' (forest plots, predicted/observed survival curves, marginal risk curves), giving a
#' single consistent look across \code{plot_cox_forest()}, \code{plot_cox_forest_multi()},
#' \code{plot_cox_survival()}, and \code{plot_cox_marginal()}.
#'
#' @param base_size Base font size (default: 12)
#' @param base_family Base font family (default: "")
#' @return A ggplot2 theme object
#' @seealso [theme_cbe()], [theme_cbe_deck()]
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() +
#'   cbe_theme_survival()
cbe_theme_survival <- function(base_size = 12, base_family = "") {
  theme_cbe(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_line(color = "grey90"),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.line.x        = ggplot2::element_line(color = "grey40"),
      legend.title        = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.9))
    )
}

#' Discrete Color Scale for Temple CBE
#'
#' @param ... Arguments passed to \code{ggplot2::scale_color_manual}
#' @return A `ggplot2` discrete color scale object.
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, color = factor(cyl))) +
#'   ggplot2::geom_point() +
#'   scale_color_cbe()
scale_color_cbe <- function(...) {
  ggplot2::scale_color_manual(values = unname(cbe_palette), ...)
}

#' Discrete Fill Scale for Temple CBE
#'
#' @param ... Arguments passed to \code{ggplot2::scale_fill_manual}
#' @return A `ggplot2` discrete fill scale object.
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), fill = factor(cyl))) +
#'   ggplot2::geom_bar() +
#'   scale_fill_cbe()
scale_fill_cbe <- function(...) {
  ggplot2::scale_fill_manual(values = unname(cbe_palette), ...)
}

# --- Formatting Helpers ---

# `digits` for the formatters below: how many decimal places (or significant
# figures for fmt_sig) to print. A fractional, negative, missing or
# non-numeric value would reach sprintf()/formatC() and fail there, or be
# silently truncated, so it is refused here with one clear message.
.check_digits <- function(digits) {
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits) ||
      !is.finite(digits) || digits < 0 || digits != trunc(digits)) {
    stop("`digits` must be a single non-negative whole number.", call. = FALSE)
  }
  invisible(as.integer(digits))
}

# a p-value or proportion: between 0 and 1; a missing value is allowed
# through (format_p_value() has a `na` text for it), including a bare NA,
# which is logical rather than numeric
.check_zero_to_one <- function(x, what) {
  if (!is.numeric(x) && !all(is.na(x))) {
    stop("`", what, "` must be numeric.", call. = FALSE)
  }
  if (any(!is.na(x) & (x < 0 | x > 1))) {
    stop("`", what, "` must be between 0 and 1.", call. = FALSE)
  }
  invisible(x)
}

#' Format a Percentage
#'
#' @param x Numeric proportion between 0 and 1
#' @param digits Number of decimal places (default: 1)
#' @return Formatted character string with '\%'
#' @export
#' @examples
#' fmt_pct(c(0.123, 0.5, 0.995))
fmt_pct <- function(x, digits = 1) {
  .check_digits(digits)
  .check_zero_to_one(x, "x")
  sprintf(paste0("%.", digits, "f%%"), 100 * x)
}

#' Format Numbers to Fixed Decimals
#'
#' @param x Numeric value
#' @param digits Number of decimal places (default: 2)
#' @return Formatted character string
#' @export
#' @examples
#' fmt_num(c(1.2345, 10.5), digits = 2)
fmt_num <- function(x, digits = 2) {
  .check_digits(digits)
  formatC(x, format = "f", digits = digits)
}

#' Format Significant Figures
#'
#' @param x Numeric value
#' @param digits Number of significant figures (default: 3)
#' @return Formatted character string
#' @export
#' @examples
#' fmt_sig(c(0.001234, 123.45), digits = 3)
fmt_sig <- function(x, digits = 3) {
  .check_digits(digits)
  trimws(formatC(x, digits = digits, format = "fg"))
}

#' Format P-Values
#'
#' Formats p-values with institutional threshold (< 0.001).
#'
#' @param p Numeric p-value
#' @return Formatted string (e.g., "p = 0.034" or "p < 0.001")
#' @export
#' @examples
#' fmt_p(c(0.0002, 0.034, 0.45, NA))
fmt_p <- function(p) {
  format_p_value(p, digits = 3, prefix = TRUE, na = "\u2014")
}

#' Format P-Values: the One Implementation
#'
#' Every p-value formatter of the package goes through this function, so the
#' threshold and the rounding are the same everywhere; the callers differ only
#' in whether the text starts with `"p"` and in what a missing value becomes.
#'
#' @param p Numeric vector of p-values.
#' @param digits Decimal places. A p-value below `10^-digits` is shown as
#'   below that threshold (`"<0.001"`).
#' @param prefix If `TRUE`, `"p = 0.034"` and `"p < 0.001"`; if `FALSE`,
#'   `"0.034"` and `"<0.001"`.
#' @param na Text for a missing p-value.
#' @return A character vector as long as `p`.
#' @keywords internal
#' @noRd
format_p_value <- function(p, digits = 3, prefix = FALSE, na = NA_character_) {
  .check_digits(digits)
  p <- as.numeric(p)
  .check_zero_to_one(p, "p")
  lim <- 10^-digits
  below <- paste0(if (prefix) "p < " else "<", formatC(lim, format = "f", digits = digits))
  out <- ifelse(
    !is.na(p) & p < lim,
    below,
    paste0(if (prefix) "p = " else "", formatC(p, format = "f", digits = digits))
  )
  out[is.na(p)] <- na
  as.character(out)
}

#' Format Hazard Ratio and Confidence Interval
#'
#' @param hr Point estimate for Hazard Ratio
#' @param conf_low Lower 95\% confidence limit
#' @param conf_high Upper 95\% confidence limit
#' @param digits Number of decimal places (default: 2)
#' @return Formatted string (e.g., "HR 1.25 (95\% CI 1.05--1.48)")
#' @export
#' @examples
#' fmt_hr(1.25, 1.05, 1.48)
fmt_hr <- function(hr, conf_low, conf_high, digits = 2) {
  .check_digits(digits)
  sprintf(
    "HR %s (95%% CI %s\u2013%s)",
    fmt_num(hr, digits),
    fmt_num(conf_low, digits),
    fmt_num(conf_high, digits)
  )
}

#' Combine Character Vector into Natural-Language Words
#'
#' @param x Character vector
#' @param none Fallback text when vector is empty (default: "none")
#' @return Character string (e.g., "A, B, and C")
#' @export
#' @examples
#' words(c("A", "B", "C"))
#' words(character())
words <- function(x, none = "none") {
  if (length(x) == 0) return(none)
  if (requireNamespace("knitr", quietly = TRUE)) {
    as.character(knitr::combine_words(x))
  } else {
    n <- length(x)
    if (n == 1) {
      as.character(x)
    } else if (n == 2) {
      paste(x, collapse = " and ")
    } else {
      paste0(paste(x[-n], collapse = ", "), ", and ", x[n])
    }
  }
}
