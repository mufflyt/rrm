#' @title TikTok Research API Authentication
#' @description OAuth client-credentials flow for TikTok Research API.

# Module-level token cache
.tiktok_token_cache <- new.env(parent = emptyenv())
.tiktok_token_cache$access_token <- NULL
.tiktok_token_cache$expires_at <- 0

TIKTOK_TOKEN_URL <- "https://open.tiktokapis.com/v2/oauth/token/"
TIKTOK_API_BASE  <- "https://open.tiktokapis.com/v2"

#' Get TikTok access token, refreshing if needed
#'
#' Fetches a new token using client credentials if the cached token
#' is NULL or expires within 2 minutes.
#'
#' @param client_key TikTok client key (default from env)
#' @param client_secret TikTok client secret (default from env)
#' @return Access token string
tiktok_get_token <- function(
    client_key = get_config("TIKTOK_CLIENT_KEY"),
    client_secret = get_config("TIKTOK_CLIENT_SECRET")
) {
  now <- as.numeric(Sys.time())

  if (!is.null(.tiktok_token_cache$access_token) &&
      now < .tiktok_token_cache$expires_at - 120) {
    return(.tiktok_token_cache$access_token)
  }

  if (client_key == "" || client_secret == "") {
    cli::cli_abort("TikTok client_key and client_secret must be set in .env")
  }

  resp <- httr2::request(TIKTOK_TOKEN_URL) |>
    httr2::req_headers("Content-Type" = "application/x-www-form-urlencoded") |>
    httr2::req_body_form(
      client_key = client_key,
      client_secret = client_secret,
      grant_type = "client_credentials"
    ) |>
    httr2::req_retry(max_tries = 3, backoff = ~ 2) |>
    httr2::req_perform()

  data <- httr2::resp_body_json(resp)
  .tiktok_token_cache$access_token <- data$access_token
  .tiktok_token_cache$expires_at <- now + (data$expires_in %||% 7200)

  log_msg(glue::glue(
    "TikTok token refreshed, expires in {data$expires_in %||% 7200}s"
  ))
  .tiktok_token_cache$access_token
}

#' Build a TikTok API request with auth headers
#'
#' @param endpoint API endpoint path (e.g., "/research/video/query/")
#' @return An httr2 request object with auth headers set
tiktok_request <- function(endpoint) {
  token <- tiktok_get_token()
  httr2::request(paste0(TIKTOK_API_BASE, endpoint)) |>
    httr2::req_headers(
      Authorization = paste("Bearer", token),
      "Content-Type" = "application/json"
    ) |>
    httr2::req_retry(max_tries = 3, backoff = ~ 2)
}

#' Clear the cached TikTok token (useful for testing)
tiktok_clear_token <- function() {
  .tiktok_token_cache$access_token <- NULL
  .tiktok_token_cache$expires_at <- 0
  invisible(NULL)
}
