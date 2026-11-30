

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

check_key <- function(key) {
req <- httr2::request(API_BASE)
req <- httr2::req_url_path_append(req, "api", "usage")
req <- httr2::req_auth_bearer_token(req, key)
req <- httr2::req_timeout(req, 15)
req <- httr2::req_error(req, is_error = function(resp) FALSE)

resp <- tryCatch(
  httr2::req_perform(req),
  error = function(e) NULL
)
if (is.null(resp)) return(NA)
status <- httr2::resp_status(resp)
if (status >= 200 && status < 300) return(TRUE)
if (status == 401) return(FALSE)
NA
}

authenticate <- function() {
  start <- tryCatch({
    req <- httr2::request(API_BASE)
    req <- httr2::req_url_path_append(req, "auth", "start")
    req <- httr2::req_timeout(req, 15)
    resp <- httr2::req_perform(req)
    httr2::resp_body_json(resp)},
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

  req <- httr2::request(start$poll_url)
  req <- httr2::req_url_query(req, wait = 1, format = "token")
  req <- httr2::req_timeout(req, 40)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

resp <- tryCatch(
  httr2::req_perform(req),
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
 