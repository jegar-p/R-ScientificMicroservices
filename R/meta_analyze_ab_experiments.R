#' Combine AB test results for a summary uplift and p-value
#'
#' @description meta_analyze_ab_experiments combines experiments with binomial outcomes (successes and trials), reporting the summary uplift and p-value.
#' @param successes_base Count of responses in the base condition
#' @param base_n Count of visitors exposed to the base condition
#' @param successes_variant Count of responses in the base condition
#' @param variant_n Count of visitors exposed to the base condition
#' @return Summary uplift and p-value of a meta-analysis of online controlled experiments
#' @examples 
#' \dontrun{meta_analyze_ab_experiments(c(10, 11, 12), c(50, 50, 50), c(12, 13, 14), c(50, 50, 50))}
#' @export
meta_analyze_ab_experiments <- function(successes_base, base_n, successes_variant, variant_n)
    {
    
    key <- test_key()
    mydata <- data.table::data.table("successes_base"  = successes_base, "trials_base" = base_n, "successes_variant" = successes_variant, "trials_variant" = variant_n)
        jsondataset <- jsonlite::toJSON(mydata)
    response <- httr::POST("https://api.scientificmicroservices.com/meta_analyze_ab_experiments",
                                                    httr::add_headers("Authorization"  = paste("Bearer", Sys.getenv("SCIMI_TOKEN")),
                                                                'Content-Type' = "application/json"),
                                                    body = jsondataset, encode = 'json')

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

return(x)
}
