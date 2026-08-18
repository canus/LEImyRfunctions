#' Safely Split Names (from 1 field to 2 fields)
#'
#' This function is used on exports from Converis (LEI CRIS software) containing the column "person_calculated_name".
#' The value of the fields in this column is predominantly 2 names in the following format: Onzenoort, Eline (Onzenoort E.C. van).
#' Using the following code the field will be split in 2 fields each containing one of the names:
#' split_names <- t(sapply(data_export$person_calculated_name, split_name))
#' split_df <- as.data.frame(split_names, stringsAsFactors = FALSE)
#' colnames(split_df) <- c("name_1", "name_2")
#'
#'
#' @param name split value (when format "naam, voornaam (naam voorletters tussenvoegsel)")
#'
#' @returns if the value has the correct format the value is split in 2 diffrent columns "name1" and "name 2" or if it is not the correct format the value is put only in the column "name1"
#' @export
#'
#' @examples
#' name1 <- "Onzenoort, Eline (Onzenoort E.C. van)"
#' result1 <- split_name(name1)
#' result1 <- split_name(name1)
#' print(result1)
#'
#' @examples
#' name2 <- "Jane Smith"
#' result2 <- split_name(name2)
#' print(result2)

split_name <- function(name) {
  split_result <- strsplit(name, " \\(")[[1]]
  if (length(split_result) == 2) {
    # Remove the trailing parenthesis from the second part
    split_result[2] <- sub("\\)$", "", split_result[2])
    return(split_result)
  } else {
    # Return NA or some default if the split didn't work as expected
    return(c(split_result[1], NA))
  }
}
