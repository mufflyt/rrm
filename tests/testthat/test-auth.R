# --- TikTok Auth Tests ---

test_that("tiktok_clear_token resets cache", {
  # Manually set a cached token
  .tiktok_token_cache$access_token <- "fake_token"
  .tiktok_token_cache$expires_at <- as.numeric(Sys.time()) + 9999

  tiktok_clear_token()

  expect_null(.tiktok_token_cache$access_token)
  expect_equal(.tiktok_token_cache$expires_at, 0)
})

test_that("tiktok_get_token returns cached token when not expired", {
  # Pre-populate cache with a token that won't expire for a while
  .tiktok_token_cache$access_token <- "cached_token_123"
  .tiktok_token_cache$expires_at <- as.numeric(Sys.time()) + 9999

  result <- tiktok_get_token(client_key = "k", client_secret = "s")
  expect_equal(result, "cached_token_123")

  # Clean up

  tiktok_clear_token()
})

test_that("tiktok_get_token refreshes when cache is expired", {
  tiktok_clear_token()

  local_mocked_bindings(
    req_perform = function(...) "mock_resp",
    resp_body_json = function(...) list(access_token = "new_token", expires_in = 7200),
    .package = "httr2"
  )

  result <- tiktok_get_token(client_key = "key", client_secret = "secret")
  expect_equal(result, "new_token")

  tiktok_clear_token()
})

test_that("tiktok_get_token errors on empty credentials", {
  tiktok_clear_token()
  expect_error(
    tiktok_get_token(client_key = "", client_secret = ""),
    "must be set"
  )
})

test_that("tiktok_request returns httr2 request object", {
  # Pre-load a cached token so tiktok_request doesn't hit the network

  .tiktok_token_cache$access_token <- "test_token"
  .tiktok_token_cache$expires_at <- as.numeric(Sys.time()) + 9999

  req <- tiktok_request("/research/video/query/")

  expect_s3_class(req, "httr2_request")
  expect_true(grepl("tiktokapis\\.com", req$url))
  expect_true(grepl("/research/video/query/", req$url))

  tiktok_clear_token()
})

test_that("tiktok_request includes Authorization header", {
  .tiktok_token_cache$access_token <- "my_bearer_token"
  .tiktok_token_cache$expires_at <- as.numeric(Sys.time()) + 9999

  req <- tiktok_request("/test/endpoint")

  # httr2 stores headers in various internal formats; check via dry_run capture
  req_text <- paste(capture.output(print(req)), collapse = "\n")
  expect_true(grepl("Bearer", req_text) || grepl("Authorization", req_text))

  tiktok_clear_token()
})

# --- Instagram Auth Tests ---

test_that("instagram_request returns httr2 request object", {
  req <- instagram_request("/ig_hashtag_search", access_token = "test_token")

  expect_s3_class(req, "httr2_request")
  expect_true(grepl("graph\\.facebook\\.com", req$url))
  expect_true(grepl("ig_hashtag_search", req$url))
})

test_that("instagram_request includes access_token in URL", {
  req <- instagram_request("/me", access_token = "abc123")
  expect_true(grepl("access_token=abc123", req$url))
})

test_that("instagram_validate_token returns FALSE for empty token", {
  result <- instagram_validate_token(access_token = "")
  expect_false(result)
})

test_that("instagram_validate_token returns TRUE for valid token", {
  local_mocked_bindings(
    req_perform = function(...) "mock_resp",
    resp_body_json = function(...) list(data = list(is_valid = TRUE)),
    .package = "httr2"
  )

  result <- instagram_validate_token(access_token = "valid_token")
  expect_true(result)
})

test_that("instagram_validate_token returns FALSE for invalid token", {
  local_mocked_bindings(
    req_perform = function(...) "mock_resp",
    resp_body_json = function(...) list(data = list(is_valid = FALSE)),
    .package = "httr2"
  )

  result <- instagram_validate_token(access_token = "invalid_token")
  expect_false(result)
})

test_that("instagram_validate_token handles network error gracefully", {
  local_mocked_bindings(
    req_perform = function(...) stop("Connection refused"),
    .package = "httr2"
  )

  result <- instagram_validate_token(access_token = "some_token")
  expect_false(result)
})

test_that("instagram_refresh_token returns new token", {
  local_mocked_bindings(
    req_perform = function(...) "mock_resp",
    resp_body_json = function(...) list(access_token = "refreshed_token", expires_in = 5184000),
    .package = "httr2"
  )

  result <- instagram_refresh_token(access_token = "old_token")
  expect_equal(result, "refreshed_token")
})

test_that("instagram_account_id reads from config", {
  withr::with_envvar(c(INSTAGRAM_BUSINESS_ACCOUNT_ID = "12345"), {
    result <- instagram_account_id()
    expect_equal(result, "12345")
  })
})
