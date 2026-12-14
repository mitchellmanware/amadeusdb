################################################################################
#' Generate an inclusive sequence of years
#' @description
#' Validate all supplied years against configurable lower and upper bounds,
#' then generate every year from the smallest requested year through the
#' largest, including both endpoints.
#' @param year numeric(1 or more). A non-empty vector of non-missing,
#'   integer-valued years between `min` and `max`, inclusive.
#'   A single year, two endpoints, or a longer vector may be supplied in
#'   any order; repeated years are accepted.
#' @param min numeric(1). Inclusive lower bound for year validation.
#' @param max numeric(1). Inclusive upper bound for year validation.
#' @details Gaps are filled automatically: `c(2018, 2023)` and
#'   `c(2018, 2020, 2023)` both return `2018:2023`.
#'   If any requested year is below `min` or above `max`,
#'   the entire request raises an error; years are not filtered or truncated.
#'   Remote file availability is not checked.
#' @return Numeric vector of consecutive years in ascending order, including
#'   both endpoints. A single input year returns one value.
#' @note Adapted from the internal `sequence_years()` helper in the
#'   \pkg{amadeus} package, source file `R/utils-time.R`. This local
#'   implementation retains the upstream behavior because the helper is not
#'   exported by \pkg{amadeus}.
#' @seealso \url{https://github.com/NIEHS/amadeus/blob/main/R/utils-time.R}
#' @keywords internal
#' @noRd
sequence_years <- function(
  year,
  min = 1950,
  max = as.integer(format(Sys.Date(), "%Y"))
) {
  # ----------------------------------------------------------------------------
  # Validate every supplied year before selecting the range.
  checkmate::assert_integerish(
    year,
    min.len = 1L,
    lower = min,
    upper = max,
    any.missing = FALSE
  )
  # ----------------------------------------------------------------------------
  # Find the earliest and latest years.
  int_years <- range(year)
  # ----------------------------------------------------------------------------
  # Generate the inclusive sequence.
  seq(int_years[1L], int_years[2L], by = 1)
}
