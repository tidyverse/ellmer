local_chatgpt <- function(env = caller_env()) {
  skip_if_not_installed("httpuv")
  skip_if_not_installed("filelock")
  skip_if_not_installed("uuid")
  skip_if_not_installed("jose")
  skip_if_not_installed("openssl")
  withr::local_envvar(
    R_USER_CONFIG_DIR = withr::local_tempdir(.local_envir = env),
    .local_envir = env
  )

  # Simulate OpenAI, but let the browser redirect hit the real loopback listener.
  state <- new.env()
  state$scope <- "offline_access resource.invoke chatgpt.tokens.use.direct"
  state$expires <- 3600
  issuer <- "https://auth.openai.com"
  key <- openssl::rsa_keygen()
  public <- jsonlite::parse_json(jose::write_jwk(as.list(key)$pubkey))
  public$kid <- "test"
  browser <- function(url) {
    query <- url_parse(url)$query
    state$query <- query
    req <- request(query$redirect_uri) |>
      req_url_query(code = "code", state = query$state, client_id = "issued")
    state$redirect <- req_perform_promise(req, mock = NULL)
  }
  withr::local_options(browser = browser, .local_envir = env)
  respond <- function(...) response_json(body = list(...))
  local_mocked_responses(
    function(req) {
      switch(
        url_parse(req$url)$path,
        "/.well-known/openid-configuration" = respond(
          issuer = issuer,
          authorization_endpoint = paste0(issuer, "/authorize"),
          token_endpoint = paste0(issuer, "/token"),
          jwks_uri = paste0(issuer, "/keys"),
          revocation_endpoint = paste0(issuer, "/revoke")
        ),
        "/keys" = respond(keys = list(public)),
        "/token" = {
          body <- lapply(req_get_body(req), as.character)
          expect_equal(body$client_id, "issued")
          if (body$grant_type == "refresh_token") {
            expect_equal(body$refresh_token, "test-refresh")
            if (!is.null(state$refresh_error)) {
              return(response_json(
                400,
                body = list(error = state$refresh_error)
              ))
            }
            return(respond(
              access_token = "fresh-access",
              refresh_token = "fresh-refresh",
              scope = state$scope,
              expires_in = 3600
            ))
          }
          expect_equal(body$code, "code")
          expect_equal(
            state$query$code_challenge,
            jose::base64url_encode(openssl::sha256(charToRaw(
              body$code_verifier
            )))
          )
          claims <- jose::jwt_claim(
            iss = issuer,
            aud = "issued",
            sub = "user",
            nonce = state$nonce %||% state$query$nonce,
            exp = Sys.time() + 3600
          )
          respond(
            id_token = jose::jwt_encode_sig(
              claims,
              key,
              header = list(kid = "test")
            ),
            access_token = "test-access",
            refresh_token = "test-refresh",
            scope = state$scope,
            expires_in = state$expires
          )
        },
        "/revoke" = {
          state$revoked <- as.character(req_get_body(req)$token)
          response(200L)
        },
        "/v1/models" = {
          state$request <- req
          respond(
            models = list(
              list(slug = "hidden", visibility = "hide"),
              list(
                slug = "visible",
                display_name = "Visible",
                visibility = "list",
                context_window = 100000
              )
            )
          )
        },
        stop("Unexpected request")
      )
    },
    env = env
  )
  state
}

test_that("ChatGPT registers once and signs out of the selected profile", {
  state <- local_chatgpt()
  chatgpt_login()
  first <- state$query
  expect_equal(first$client_id, "dynamic_agent_client")
  expect_equal(first$agent_name_hint, "ellmer")
  expect_match(first$ext_agent_host_id, "^urn:uuid:")
  chatgpt_logout()
  expect_equal(state$revoked, "test-refresh")
  expect_error(models_chatgpt(), "chatgpt_login")

  chatgpt_login()
  expect_equal(state$query$client_id, "issued")
  expect_null(state$query$agent_name_hint)
  expect_equal(state$query$ext_agent_host_id, first$ext_agent_host_id)
  expect_false(identical(state$query$nonce, first$nonce))
})

test_that("ChatGPT checks identity and plan consent", {
  state <- local_chatgpt()
  state$nonce <- "wrong"
  expect_error(chatgpt_login(), "nonce")
  state$nonce <- NULL
  state$scope <- "openid"
  expect_error(chatgpt_login(), "plan")
  state$scope <- "chatgpt.tokens.use.direct"
  chatgpt_login()
  expect_equal(state$query$client_id, "issued")
  expect_equal(state$query$prompt, "consent")
})

test_that("plan models use the selected profile and rotated credentials", {
  state <- local_chatgpt()
  withr::local_envvar(
    OPENAI_BASE_URL = "https://example.org",
    OPENAI_API_KEY = "unused"
  )
  state$expires <- 0
  chatgpt_login("work")
  expect_error(models_chatgpt(), "chatgpt_login")
  models <- models_chatgpt("work")
  expect_equal(models$id, "visible")
  expect_equal(models$max_context_length, 100000)
  expect_equal(req_get_url(state$request), "https://api.openai.com/v1/models")
  auth <- req_get_headers(state$request, "reveal")$Authorization
  expect_equal(auth, "Bearer fresh-access")
  chatgpt_logout("work")
  expect_equal(state$revoked, "fresh-refresh")
})

test_that("an invalid refresh grant requires a new sign-in", {
  state <- local_chatgpt()
  state$expires <- 0
  state$refresh_error <- "invalid_grant"
  chatgpt_login()
  expect_error(models_chatgpt(), "chatgpt_login")
  state$refresh_error <- NULL
  expect_error(models_chatgpt(), "chatgpt_login")
})
