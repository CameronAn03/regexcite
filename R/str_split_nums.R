#' Split a string and convert to numeric
#'
#' @param string A character vector with, at most, one element.
#' @inheritParams stringr::str_split
#'
#' @return A numeric vector.
#' @export
#'
#' @examples
#' x <- "1,2,3"
#' str_split_nums(x, pattern = ",")
#' str_split_nums(x, pattern = ",", n = 2)
#'
#' y <- "192.168.0.1"
#' str_split_nums(y, pattern = stringr::fixed("."))
str_split_nums <- function(string, pattern, n = Inf) {
  stopifnot(is.character(string), length(string) <= 1)
  if (length(string) == 1) {
    pieces <- stringr::str_split(string = string, pattern = pattern, n = n)[[1]]
    nums <- as.numeric(pieces)

    # include warning if non-numeric value
    #if (any(is.na(nums)) & !is.na(pieces)) {
    #  warning("NAs introduced by coercion", call. = F)
    #}

    nums

  } else {
    numeric()
  }
}
