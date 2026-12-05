#' Convenience functions for dealing with financial years
#' 
#' @description Financial-year functions from the \code{\link[fy]{fy-package}},
#' with character output from \code{yr2fy} and \code{date2fy}, and the
#' legacy function \code{fy.year}.
#'
#' @name is.fy
#' @aliases fy.year yr2fy fy2yr fy2date date2fy
#' @usage
#' is.fy(x)
#'
#' fy.year(yr_ending)
#'
#' yr2fy(...)
#'
#' fy2yr(x, validate = TRUE)
#'
#' fy2date(x, validate = TRUE)
#'
#' date2fy(...)
#' @param x A character vector suspected to represent financial years.
#' @param yr_ending An integer representing a year.
#' @param ... Arguments passed to \code{\link[fy]{yr2fy}} (including
#' \code{yr_ending} and optionally \code{assume1901_2100}) or
#' \code{\link[fy]{date2fy}} (a date or date string), respectively.
#' @param validate Whether to validate financial-year inputs.
#' @details See \code{\link[fy]{is_fy}} for permitted financial-year formats.
#' The \code{2012-13} form is preferred and will improve performance.
#'
#' @return For \code{is.fy}, a logical indicating whether its argument is a
#' financial year. For \code{fy.year}, \code{yr2fy}, and \code{date2fy},
#' a character vector representing financial years.
#'
#' \code{fy.year} is deprecated in favour of \code{yr2fy}.
#'
#' \code{fy2yr} converts a financial year to the year ending: \code{fy2yr("2016-17")} returns 2017. \code{yr2fy} is the inverse: \code{yr2fy(fy2yr("2016-17")) == "2016-17"}.
#'
#' \code{fy2date} converts a financial year to a Date representing 30 June of the financial year ending.
#'
#' \code{date2fy} converts a date to the corresponding financial year.
#'
#' @importFrom fy validate_fys_permitted
#' 
#' @examples
#' is.fy("2012-13")
#' is.fy("2012-14")
#' yr2fy(2012)
#' fy2yr("2015-16")
#' date2fy("2014-08-09")
#' @export is.fy fy.year yr2fy fy2yr fy2date date2fy 
NULL

is.fy <- fy::is_fy

fy.year <- function(yr_ending) {
  paste0(as.integer(yr_ending) - 1, "-", substr(yr_ending, 3, 4))
}

yr2fy <- function(...) as.character(fy::yr2fy(...))
fy2yr <- fy::fy2yr
fy2date <- fy::fy2date
date2fy <- function(...) as.character(fy::date2fy(...))
qtr2fy <- function(...) as.character(fy::qtr2fy(...))


max_fy2yr <- function(x) fy2yr(max(x))
min_fy2yr <- function(x) fy2yr(min(x))

all_fy <- function(x, permitted = NULL) {
  if (is.null(permitted)) {
    all(fy::is_fy(x), na.rm = TRUE)
  } else {
    !anyNA(fmatch(x, permitted))
  }
}

is_fy2 <- fy::is_fy



