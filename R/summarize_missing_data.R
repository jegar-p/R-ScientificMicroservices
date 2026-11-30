#' Get a report of missing values in a dataframe by row and column
#'
#' @description summarize_missing_data takes a dataframe and reports the percentage of missing data by row and column.
#' @param missing_data A data.frame with potentially missing data.
#' @return A summary of percentage of missing data by row and column.
#' @examples 
#' \dontrun{summarize_missing_data(missing_data = data.frame(c(10, 11, 12), c(50, NA, 50), c(NA, NA, 14), c(50, 50, NA)))}
#' @export
summarize_missing_data <- function(missing_data)
  # Get a summary of the missing data in your dataset by row and column.
{
  key <- test_key()
  response <- httr::POST("https://api.scientificmicroservices.com/summarize_missing_data",
                                                  httr::add_headers( "Authorization"  = paste("Bearer", Sys.getenv("SCIMI_TOKEN")),
                                                                    'Content-Type' = "application/json"),
                                                  body = jsonlite::toJSON(secure_missing_dataset(missing_data)),
                                                  encode = 'json')

  if (httr::http_error(response)) {
    
    # Default error message
    error_msg <- sprintf("API request failed with HTTP status %s", httr::status_code(response))  

    parsed_error <- try(
      jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8")), 
      silent = TRUE
    )
    
    if (!inherits(parsed_error, "try-error") && !is.null(parsed_error$error)) {
      error_msg <- sprintf("API Error (%s): %s", httr::status_code(response), parsed_error$error)
    }
    
    stop(error_msg, call. = FALSE)
  }

  parsed_text <- httr::content(response, as = "text", encoding = "UTF-8")
  x <- jsonlite::fromJSON(parsed_text)
  x$rows$row <- x$rows$row +1
  return(x)
}


