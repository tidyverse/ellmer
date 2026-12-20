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
  state$requests <- list()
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
          state$id_token <- jose::jwt_encode_sig(
            claims,
            key,
            header = list(kid = "test")
          )
          respond(
            id_token = state$id_token,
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
        "/v1/responses" = {
          expect_equal(req_get_url(req), "https://api.openai.com/v1/responses")
          body <- req_get_body(req)
          expect_true(body$stream)
          expect_false(body$store)
          state$requests <- append(state$requests, list(body))
          events <- state$events[[length(state$requests)]]
          path <- withr::local_tempfile(.local_envir = env)
          writeLines(events, path)
          url <- paste0(
            "file:///",
            sub("^/", "", normalizePath(path, winslash = "/"))
          )
          req_perform_connection(request(url), mock = NULL)
        },
        stop("Unexpected request")
      )
    },
    env = env
  )
  state
}

chatgpt_events <- function(output) {
  event <- function(...) {
    paste0("data: ", jsonlite::toJSON(list(...), auto_unbox = TRUE), "\n")
  }
  if (is.character(output)) {
    delta <- event(type = "response.output_text.delta", delta = output)
    output <- list(
      type = "message",
      content = list(list(type = "output_text", text = output))
    )
  } else {
    delta <- NULL
  }
  c(
    delta,
    event(
      type = "response.completed",
      response = list(
        status = "completed",
        output = list(output),
        usage = list(input_tokens = 20, output_tokens = 5)
      )
    )
  )
}

test_that("plan chats replay only the current turns and registered tools", {
  state <- local_chatgpt()
  chatgpt_login()
  state$events <- list(
    chatgpt_events(list(
      type = "function_call",
      name = "read_source",
      id = "fc_item",
      call_id = "call_1",
      arguments = "{}"
    )),
    chatgpt_events("-1"),
    chatgpt_events("New answer")
  )
  chat <- chat("chatgpt/test-model", system_prompt = "Be brief.", echo = "none")
  read_source <- function() "x - y"
  chat$register_tool(tool(read_source, "Read the example."))
  expect_equal(as.character(chat$chat("Read the code")), "-1")
  expect_equal(chat$last_turn()@tokens[[1]], 20)
  expect_true(is.na(chat$last_turn()@cost))
  body <- state$requests[[2]]
  expect_equal(body$model, "test-model")
  expect_equal(body$instructions, "Be brief.")
  expect_null(body$tools)
  expect_equal(body$input[[1]]$type, "additional_tools")
  expect_equal(body$input[[1]]$role, "developer")
  expect_equal(body$input[[1]]$tools[[1]]$name, "read_source")
  expect_equal(body$input[[3]]$call_id, "call_1")
  expect_equal(body$input[[4]]$call_id, "call_1")
  expect_equal(body$input[[4]]$output, "x - y")

  chat$set_turns(list())
  chat$set_tools(list())
  chunks <- coro::collect(chat$stream("Next"))
  expect_equal(chunks[[1]], "New answer")
  expect_length(state$requests[[3]]$input, 1)
})

test_that("structured and async plan chats use streaming HTTP even when silent", {
  state <- local_chatgpt()
  chatgpt_login()
  state$events <- list(chatgpt_events('{"value":5}'), chatgpt_events("ok"))
  chat <- chat_chatgpt(
    model = "test-model",
    params = params(reasoning_effort = "low")
  )
  result <- chat$chat_structured(
    "2+3",
    type = type_object(value = type_integer())
  )
  expect_equal(result$value, 5)
  expect_equal(state$requests[[1]]$text$format$type, "json_schema")
  expect_equal(state$requests[[1]]$reasoning$effort, "low")
  expect_equal(sync(chat$chat_async("Next")), "ok")
})

test_that("plan chats don't send requests to API-only endpoints", {
  chat <- chat_chatgpt(model = "test-model")
  expect_error(chat$file_list(), class = "not_implemented")
  expect_error(chat$token_count("hi"), class = "not_implemented")
  expect_error(batch_chat(chat, list("hi"), tempfile()), "Batch requests")
  expect_error(parallel_chat(chat, list("hi")), "parallel")
})

test_that("a dropped stream does not produce a successful empty answer", {
  state <- local_chatgpt()
  chatgpt_login()
  state$events <- list(
    'data: {"type":"response.output_text.delta","delta":"partial"}\n'
  )
  chat <- chat_chatgpt(echo = "none")
  expect_error(chat$chat("Hi"), "ended before")
  expect_equal(chat$last_turn()@text, "partial")
})

test_that("ChatGPT usage errors direct users to their plan settings", {
  state <- local_chatgpt()
  chatgpt_login()
  error <- list(
    code = "subscription_sharing_usage_limit_exceeded",
    message = "Limit reached"
  )
  event <- list(type = "response.failed", response = list(error = error))
  state$events <- list(paste0(
    "data: ",
    jsonlite::toJSON(event, auto_unbox = TRUE),
    "\n"
  ))
  chat <- chat_chatgpt(echo = "none")
  expect_error(chat$chat("Hi"), "chatgpt.com/settings/usage")
  local_mocked_responses(function(req) {
    response_json(429, body = list(error = error))
  })
  expect_error(models_chatgpt(), "chatgpt.com/settings/usage")
})

test_that("ChatGPT registers once and signs out of the selected profile", {
  state <- local_chatgpt()
  chatgpt_login()
  first <- state$query
  expect_equal(first$client_id, "dynamic_agent_client")
  expect_equal(first$agent_name_hint, "ellmer")
  expect_match(first$ext_agent_host_id, "^urn:uuid:")
  chatgpt_login()
  expect_identical(state$query, first)
  chatgpt_logout()
  expect_equal(state$revoked, "test-refresh")
  expect_error(models_chatgpt(), "chatgpt_login")

  chatgpt_login()
  expect_equal(state$query$client_id, "issued")
  expect_null(state$query$agent_name_hint)
  expect_null(state$query$id_token_hint)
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
  identity <- state$id_token
  state$scope <- "chatgpt.tokens.use.direct"
  chatgpt_login()
  expect_equal(state$query$client_id, "issued")
  expect_equal(state$query$prompt, "consent")
  expect_identical(state$query$id_token_hint, identity)
})

test_that("plan models use the selected profile and rotated credentials", {
  state <- local_chatgpt()
  local_model_listings()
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
  work <- chat_chatgpt(model = "visible", profile = "work")
  personal <- chat_chatgpt(model = "visible")
  expect_equal(work$get_max_context_length(), 100000)
  expect_error(personal$get_max_context_length(), "chatgpt_login")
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
