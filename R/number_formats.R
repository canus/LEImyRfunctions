#' format_dutch: no decimal
#'
#' The function format_dutch(value) takes a numeric value (with no decimals) and formats the value according to Dutch number format
#' @param x is a numeric value without decimals
#'
#' @returns The numeric input in the Dutch format
#' @export
#'
#' @examples
#' value <- 1000
#' value_format <- format_dutch(value)
#' value_format


format_dutch <- function(x) {
  format(
    x,
    big.mark = ".",      # Use dot as thousands separator
    decimal.mark = ",",  # Use comma as decimal mark
    trim = TRUE,
    scientific = FALSE,
    nsmall = 0           # Number of decimal places (adjust as needed)
  )
}



#' round1: round function
#'
#' The function round1(value) takes a numeric value and rounds it to 1 decimal place
#' @param x is a numeric value that includes decimal places
#'
#' @returns The numeric input with 1 decimal place
#' @export
#'
#' @examples
#' value <- 10.948
#' value_rnd_1 <- round1(value)
#' value_rnd_1

  round1 <- function(x){
    round(x, 1)
  }


#' format_dutch_1: 1 decimal
#'
#' The function format_dutch_1(round1(value)) takes  a numeric value (with 1 decimal) and formats the value according to Dutch number format
#' @param x is a numeric value that could include multiple decimal places
#'
#' @returns The numeric input in the Dutch format with 1 decimal place
#' @export
#'
#' @examples
#' value <- 1000.7
#' value_1_format <- format_dutch_1(round1(value))
#' value_1_format


format_dutch_1 <- function(x) {
  format(
    x,
    big.mark = ".",      # Use dot as thousands separator
    decimal.mark = ",",  # Use comma as decimal mark
    trim = TRUE,
    scientific = FALSE,
    nsmall = 1           # Number of decimal places (adjust as needed)
  )
}




#' round2: round function
#'
#' The function round2(value) takes a numeric value and rounds it to 2 decimal places
#' @param x is a numeric value that includes decimal places
#'
#' @returns The numeric input with 2 decimal place
#' @export
#'
#' @examples
#' value <- 10.948
#' value_rnd_2 <- round2(value)
#' value_rnd_2

  round2 <- function(x){
    round(x, 2)
  }




#' format_dutch_2: 2 decimal
#'
#' The function format_dutch_2(round2(value)) takes a numeric value (with 2 decimals) and formats the value according to Dutch number format
#' @param x is a numeric value that could include multiple decimal places
#'
#' @returns The numeric input in the Dutch format with 2 decimal places
#' @export
#'
#' @examples
#' value <- 1000.754
#' value_2_format <- format_dutch_2(round2(value))
#' value_2_format


format_dutch_2 <- function(x) {
  format(
    x,
    big.mark = ".",      # Use dot as thousands separator
    decimal.mark = ",",  # Use comma as decimal mark
    trim = TRUE,
    scientific = FALSE,
    nsmall = 2           # Number of decimal places (adjust as needed)
  )
}




