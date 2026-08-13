#' Get a graph of missing values in a dataframe by row and column
#'
#' @description MissingGraph takes a dataframe and returns a png representing the row and column of missing data.
#' @param missing_data A data.frame with potentially missing data.
#' @param key The API key received from scientificmicroservices.com . Can be left blank if the value is stored as 'scimicro_key' in .Renviron
#' @param email The user email provided to receive the API key.
#' @param file_name The desired file name for the output image.

#' @return A graph as png, saved as 'missing_data_graph.png'
#' @examples 
#' \dontrun{MissingGraph(missing_data = data.frame("a" = c(10, 11, 12), "b" =  c(50, NA, 50), "c" =  c(NA, NA, 14), "d" =  c(50, 50, NA)), email = 'info@scientificmicroservices.com')}
#' @export
MissingGraph <- function(missing_data, email = "", key = "", file_name = "missing_data_graph.png")
  # Get a summary of the missing data in your dataset by row and column.
{
  if(key == "")
  {key <- test_key()}
  response <- httr::POST(
  url = "https://api.scientificmicroservices.com/missinggraph",
  httr::add_headers(
    'email' = email,
    'key' = key,
    'Content-Type' = "application/json"
  ),
  body = jsonlite::toJSON(secure_missing_dataset(missing_data)), 
  encode = 'json'
)

if (httr::http_error(response)) {
  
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

raw_image_data <- httr::content(response, as = "raw")
writeBin(raw_image_data, file_name)
return(sprintf("The graph is saved as `%s` in your working folder", file_name)) 
}


