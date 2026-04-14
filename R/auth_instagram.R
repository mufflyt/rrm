#' @title Instagram Graph API Authentication
#' @description Long-lived token management for Instagram Graph API.

INSTAGRAM_GRAPH_API_BASE <- "https://graph.facebook.com/v19.0"

#' Build an Instagram Graph API request
#'
#' @param endpoint API endpoint (e.g., "/ig_hashtag_search")
#' @param access_token Long-lived access token (default from env)
#' @return An httr2 request object with access_token query param
instagram_request <- function(
    endpoint,
    access_token = get_config("INSTAGRAM_ACCESS_TOKEN")
) {
  httr2::request(paste0(INSTAGRAM_GRAPH_API_BASE, endpoint)) |>
    httr2::req_url_query(access_token = access_token) |>
    httr2::req_retry(max_tries = 3, backoff = ~ 2)
}

#' Get the Instagram business account ID from config
#'
#' @return Business account ID string
instagram_account_id <- function() {
  get_config("INSTAGRAM_BUSINESS_ACCOUNT_ID")
}

#' Validate the current Instagram access token
#'
#' @param access_token Token to validate (default from env)
#' @return TRUE if valid, FALSE otherwise
instagram_validate_token <- function(
    access_token = get_config("INSTAGRAM_ACCESS_TOKEN")
) {
  if (access_token == "") {
    log_msg("No Instagram access token configured", "WARN")
    return(FALSE)
  }

  resp <- tryCatch({
    httr2::request(paste0(INSTAGRAM_GRAPH_API_BASE, "/debug_token")) |>
      httr2::req_url_query(
        input_token = access_token,
        access_token = access_token
      ) |>
      httr2::req_perform()
  }, error = function(e) {
    log_msg(glue::glue("Token validation failed: {e$message}"), "ERROR")
    return(NULL)
  })

  if (is.null(resp)) return(FALSE)

  data <- httr2::resp_body_json(resp)
  is_valid <- isTRUE(data$data$is_valid)
  if (!is_valid) {
    log_msg("Instagram token is invalid or expired", "ERROR")
  }
  is_valid
}

#' Refresh a long-lived Instagram token (60-day expiry)
#'
#' @param access_token Current token
#' @return New long-lived token string
instagram_refresh_token <- function(
    access_token = get_config("INSTAGRAM_ACCESS_TOKEN")
) {
  resp <- httr2::request(
    paste0(INSTAGRAM_GRAPH_API_BASE, "/oauth/access_token")
  ) |>
    httr2::req_url_query(
      grant_type = "fb_exchange_token",
      fb_exchange_token = access_token
    ) |>
    httr2::req_perform()

  data <- httr2::resp_body_json(resp)
  log_msg(glue::glue(
    "Instagram token refreshed, expires in {data$expires_in %||% 5184000}s"
  ))
  data$access_token
}
