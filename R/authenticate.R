# test_key <- function() {
#   # Check if the key exists in the current environment, and request / load a key if it isn't found. 


#   if (exists("scimicro_key") && !is.null(scimicro_key) && scimicro_key != "") {
#     return(scimicro_key)
#   } 
  
#   # Check if the key exists in the environment variables
#   scimicro_key <- Sys.getenv("scimicro_key")
  
#   if (scimicro_key == "") {
#     message("No key called 'scimicro_key' found.")
#     message("Opening browser to request a key...")
    
#     # Open the website for the user
#     utils::browseURL("https://scientificmicroservices.com/request_key.html")
    
#     new_key <- readline(prompt = "Please copy and paste your key here and press Enter: ")
#     new_key <- trimws(new_key)
    
#     if (new_key == "") {
#       stop("No key provided. Operation cancelled.")
#     }
    
#     # Ask the user how they want to store the key
#     save_choice <- utils::menu(
#       choices = c("Save permanently to .Renviron (recommended)", 
#                   "Load into memory for this session only"),
#       title = "\nWould you like to save this key for future sessions?"
#     )
    
#     # Handle the user's choice
#     if (save_choice == 1) {
#       renviron_path <- file.path(Sys.getenv("HOME"), ".Renviron")
#       cat(paste0("\nscimicro_key=", new_key, "\n"), file = renviron_path, append = TRUE)
#       message("Your key will be saved to the .Renviron file and loaded into memory.")
      
#     } else if (save_choice == 2) {
#       message("Your key will be loaded into memory for this session only.")
      
#     } else {
#       stop("Key setup cancelled.")
#     }
    
#     # Load the key into the current active session regardless of the choice above
#     Sys.setenv(scimicro_key = new_key)
    
#     return(new_key)
    
#   } else {
#     return(scimicro_key)
#   }
# }

API_BASE <- "https://api.scientificmicroservices.com"
KEY_ENV  <- "SCIMI_TOKEN"
KEY_FILE <- file.path(tools::R_user_dir("scimi", "config"), "token")

if (!requireNamespace("httr2", quietly = TRUE)) {
  stop("Please install the httr2 package first: install.packages(\"httr2\")",
       call. = FALSE)
}

# --- 1. Look for an existing key ---------------------------------------------
# Order: the SCIMI_TOKEN environment variable, then the saved key file.
get_saved_key <- function() {
  key <- Sys.getenv(KEY_ENV, unset = "")
  if (nzchar(key)) {
    return(list(key = key, source = paste0("environment variable ", KEY_ENV)))
  }
  if (file.exists(KEY_FILE)) {
    key <- trimws(paste(readLines(KEY_FILE, warn = FALSE), collapse = ""))
    if (nzchar(key)) return(list(key = key, source = KEY_FILE))
  }
  NULL
}

# --- 2. Check the key still works --------------------------------------------
# Returns TRUE (accepted), FALSE (rejected as invalid/expired) or NA (could not
# tell, e.g. no network or a server error).
check_key <- function(key) {
  resp <- tryCatch(
    httr2::request(API_BASE) |>
      httr2::req_url_path_append("api", "usage") |>
      httr2::req_auth_bearer_token(key) |>
      httr2::req_timeout(15) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp)) return(NA)
  status <- httr2::resp_status(resp)
  if (status >= 200 && status < 300) return(TRUE)
  if (status == 401) return(FALSE)
  NA
}

# --- 3. Sign up / log in through the browser ---------------------------------
authenticate <- function() {
  start <- tryCatch(
    httr2::request(API_BASE) |>
      httr2::req_url_path_append("auth", "start") |>
      httr2::req_timeout(15) |>
      httr2::req_perform() |>
      httr2::resp_body_json(),
    error = function(e) {
      stop("Could not start sign-in: ", conditionMessage(e), call. = FALSE)
    }
  )

  cat("\nTo sign up or log in, open this link in your browser:\n  ",
      start$login_url, "\n", sep = "")
  cat("Your code is ", start$user_code,
      " (it should already be filled in on that page).\n\n", sep = "")
  if (interactive()) try(utils::browseURL(start$login_url), silent = TRUE)
  cat("Waiting for you to finish in the browser...\n")

  expires_in <- if (is.null(start$expires_in)) 900 else start$expires_in
  interval   <- if (is.null(start$poll_interval_seconds)) 5 else start$poll_interval_seconds
  deadline   <- Sys.time() + expires_in

  repeat {
    if (Sys.time() > deadline) {
      stop("The sign-in link expired. Run this script again.", call. = FALSE)
    }

    # wait=1 makes the server hold the request until you finish (about 20s);
    # format=token makes a successful reply just the token.
    resp <- tryCatch(
      httr2::request(start$poll_url) |>
        httr2::req_url_query(wait = 1, format = "token") |>
        httr2::req_timeout(40) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform(),
      error = function(e) NULL
    )
    if (is.null(resp)) {            # network blip: wait and try again
      Sys.sleep(interval)
      next
    }

    status <- httr2::resp_status(resp)
    body <- if (httr2::resp_has_body(resp)) {
      trimws(httr2::resp_body_string(resp))
        } else {
                ""
                }
    if (status == 200 && nzchar(body)) return(body)
    if (status == 202) { Sys.sleep(1); next }                 # still waiting
    if (status == 429) { interval <- interval + 5; Sys.sleep(interval); next }
    if (status >= 500) { Sys.sleep(interval); next }          # temporary server error
    if (status == 410) stop("The sign-in link expired. Run this script again.", call. = FALSE)
    if (status == 403) stop("Sign-in was denied.", call. = FALSE)
    stop("Sign-in failed (HTTP ", status, "): ", body, call. = FALSE)
  }
}

save_key <- function(key) {
  dir.create(dirname(KEY_FILE), recursive = TRUE, showWarnings = FALSE)
  writeLines(key, KEY_FILE)
  Sys.chmod(KEY_FILE, mode = "0600")   # owner read/write only (no effect on Windows)
  use_key(key)
}

use_key <- function(key) {
  args <- list(key)
  names(args) <- KEY_ENV
  do.call(Sys.setenv, args)
}


#' Authenticate your calls with the Scientific Microservices library
#'
#' @description Tests whether an Authentication key is available, and requests one if required.
#' @export
authenticate <- function() {
  saved <- get_saved_key()

  if (!is.null(saved)) {
    cat("Found a key (", saved$source, "). Checking it still works...\n", sep = "")
    ok <- check_key(saved$key)

    if (isTRUE(ok)) {
      use_key(saved$key)
      cat("Key is valid. You're ready to go.\n")
      return(invisible(saved$key))
    }
    if (is.na(ok)) {
      use_key(saved$key)
      warning("Couldn't verify the key just now (network or server issue). ",
              "Using it anyway.", call. = FALSE)
      return(invisible(saved$key))
    }
    cat("That key has expired or was rejected. Restarting the signin process now.\n")
  } else {
    cat("No key found. Starting the signin process.\n")
  }

  key <- authenticate()
  save_key(key)
  cat("\nSigned in. Your key was saved to ", KEY_FILE, "\n", sep = "")
  invisible(key)
}



# Using the key in later code, for example:
  # httr2::request("https://api.scientificmicroservices.com/api/usage") |>
  #   httr2::req_auth_bearer_token(Sys.getenv("SCIMI_TOKEN")) |>
  #   httr2::req_perform()
 