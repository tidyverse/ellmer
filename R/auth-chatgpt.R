#' Sign in with ChatGPT
#'
#' @description
#' `chatgpt_login()` opens your browser to authorize ellmer to use your
#' ChatGPT plan and credits. Sign in on the same computer that runs R.
#' You can [manage usage](https://chatgpt.com/settings/usage) in ChatGPT.
#'
#' ellmer saves your sign-in across R sessions and refreshes it as needed.
#' Calling `chatgpt_login()` again reuses your session while it remains valid.
#' If you disconnect ellmer in ChatGPT settings, call `chatgpt_logout()`
#' to clear the saved session before signing in again.
#'
#' @details
#' Each profile identifies one account and workspace. Use a different
#' profile name to sign in to another account or workspace. Supply the
#' same name to [chat_chatgpt()] and [models_chatgpt()].
#'
#' Credentials are stored unencrypted in the `chatgpt` subdirectory of
#' `tools::R_user_dir("ellmer", "config")`. Keep this directory private.
#' Saved chats contain the profile name and no sign-in tokens.
#'
#' `chatgpt_logout()` asks OpenAI to revoke the session and removes its
#' tokens locally. It keeps the registration for your next sign-in.
#'
#' @param profile A local name for your ChatGPT account and workspace.
#' @return Invisibly returns `NULL`.
#' @export
#' @examples
#' \dontrun{
#' chatgpt_login("work")
#' models_chatgpt("work")
#' chat <- chat_chatgpt(profile = "work")
#' chatgpt_logout("work")
#' }
chatgpt_login <- function(profile = "default") {
  check_string(profile, allow_empty = FALSE)
  if (!is.null(chatgpt_cached_token(profile))) {
    return(invisible(NULL))
  }
  check_installed(
    c("httpuv", "jose", "openssl", "uuid"),
    "to sign in with ChatGPT"
  )

  registration <- chatgpt_registration(profile)
  metadata <- oauth_server_metadata(chatgpt_issuer)
  pkce <- oauth_flow_auth_code_pkce()
  nonce <- jose::base64url_encode(openssl::rand_bytes(32))
  state <- jose::base64url_encode(openssl::rand_bytes(32))
  port <- httpuv::randomPort()
  redirect <- sprintf("http://127.0.0.1:%d/auth/callback", port)

  # The first authorization issues a new client ID in the callback.
  # oauth_flow_auth_code() would reuse the initial ID for the exchange.
  client <- oauth_client(
    id = registration$client_id %||% "dynamic_agent_client",
    metadata = metadata
  )
  url <- oauth_flow_auth_code_url(
    client,
    auth_url = metadata$authorization_endpoint,
    redirect_uri = redirect,
    scope = "openid profile email offline_access resource.invoke chatgpt.tokens.use.direct",
    state = state,
    auth_params = compact(list(
      agent_name_hint = if (is.null(registration$client_id)) "ellmer",
      id_token_hint = registration$id_token,
      prompt = if (registration$needs_consent) "consent",
      ext_agent_host_id = registration$host,
      resource = chatgpt_resource,
      nonce = nonce,
      code_challenge = pkce$challenge,
      code_challenge_method = pkce$method
    ))
  )
  callback <- chatgpt_authorize(url, port, state)
  id <- callback$client_id %||% registration$client_id
  if (
    is.null(id) ||
      !nzchar(id) ||
      id == "dynamic_agent_client" ||
      (!is.null(registration$client_id) && id != registration$client_id)
  ) {
    cli::cli_abort("ChatGPT returned a missing or unexpected client ID.")
  }

  grant <- request(metadata$token_endpoint) |>
    req_body_form(
      grant_type = "authorization_code",
      client_id = id,
      code = callback$code,
      code_verifier = pkce$verifier,
      redirect_uri = redirect,
      resource = chatgpt_resource
    ) |>
    req_perform(verbosity = 0) |>
    resp_body_json()
  subject <- chatgpt_identity(grant$id_token, metadata, id, nonce)
  store <- local_chatgpt_store()
  old <- store$profiles[[profile]]
  if (
    !is.null(old) &&
      (!identical(old$subject, subject) || !identical(old$client_id, id))
  ) {
    cli::cli_abort(
      "Use a different profile for a different ChatGPT account or workspace."
    )
  }
  store$profiles[[profile]] <- list(
    client_id = id,
    subject = subject,
    id_token = grant$id_token
  )
  chatgpt_update(store, profile, grant)
  cli::cli_inform(c(
    "Using your ChatGPT plan for profile {.val {profile}}.",
    i = "Manage usage at {.url https://chatgpt.com/settings/usage}."
  ))
  invisible(NULL)
}

#' @rdname chatgpt_login
#' @export
chatgpt_logout <- function(profile = "default") {
  check_string(profile, allow_empty = FALSE)
  store <- local_chatgpt_store()
  account <- store$profiles[[profile]]
  if (is.null(account)) {
    return(invisible(NULL))
  }
  revoked <- is.null(account$session) || chatgpt_revoke(account)
  store$profiles[[profile]]$session <- NULL
  store$profiles[[profile]]$id_token <- NULL
  chatgpt_save(store)
  if (!revoked) {
    cli::cli_warn(
      "Signed out locally. Could not confirm revocation. Disconnect ellmer in ChatGPT settings."
    )
  }
  invisible(NULL)
}

chatgpt_revoke <- function(account) {
  tryCatch(
    {
      metadata <- oauth_server_metadata(chatgpt_issuer)
      resp <- request(metadata$revocation_endpoint) |>
        req_body_form(
          token = account$session$refresh_token,
          token_type_hint = "refresh_token",
          client_id = account$client_id
        ) |>
        req_retry(max_tries = 3, retry_on_failure = TRUE) |>
        req_perform(verbosity = 0)
      resp_status(resp) == 200
    },
    httr2_error = function(err) FALSE
  )
}

# https://developers.openai.com/siwc/token-sharing-open-source/sign-in
chatgpt_issuer <- "https://auth.openai.com"
chatgpt_resource <- "https://api.openai.com/v1"

chatgpt_authorize <- function(url, port, state) {
  callback <- NULL
  reply <- function(status, body) {
    list(
      status = status,
      body = body,
      headers = list(
        `Content-Type` = "text/plain",
        `Cache-Control` = "no-store"
      )
    )
  }
  receive <- function(req) {
    if (req$REQUEST_METHOD != "GET" || req$PATH_INFO != "/auth/callback") {
      return(reply(404L, "Not found."))
    }
    query <- url_query_parse(req$QUERY_STRING)
    if (!identical(query$state, state) || anyDuplicated(names(query))) {
      return(reply(400L, "This response does not match the pending sign-in."))
    }
    callback <<- query
    reply(200L, "Return to R to finish signing in. You can close this window.")
  }
  server <- httpuv::startServer("127.0.0.1", port, list(call = receive))
  on.exit(httpuv::stopServer(server))
  cli::cli_inform(
    "Continue with ChatGPT in your browser. Press Esc or Ctrl+C to cancel."
  )
  utils::browseURL(url)
  while (is.null(callback)) {
    httpuv::service()
  }
  httpuv::service() # Finish sending the response to the browser.
  if (!is.null(callback$error) || is.null(callback$code)) {
    cli::cli_abort("ChatGPT sign-in was declined or failed.")
  }
  callback
}

chatgpt_identity <- function(token, metadata, id, nonce) {
  header <- jose::jwt_split(token)$header
  keys <- request(metadata$jwks_uri) |> req_perform() |> resp_body_json()
  key <- keep(keys$keys, \(x) identical(x$kid, header$kid) && x$kty == "RSA")
  if (!identical(header$alg, "RS256") || length(key) != 1) {
    cli::cli_abort("Unknown ChatGPT signing key or algorithm.")
  }
  claims <- jose::jwt_decode_sig(token, jose::read_jwk(key[[1]]))
  if (
    !identical(claims$iss, chatgpt_issuer) ||
      !identical(claims$aud, id) ||
      !is.numeric(claims$exp) ||
      claims$exp <= as.numeric(Sys.time()) ||
      !is_string(claims$sub)
  ) {
    cli::cli_abort("Invalid ChatGPT ID token.")
  }
  if (!identical(claims$nonce, nonce)) {
    cli::cli_abort("The ChatGPT ID token did not match the sign-in nonce.")
  }
  claims$sub
}

chatgpt_update <- function(store, profile, grant) {
  scopes <- strsplit(grant$scope %||% "", " +")[[1]]
  store$profiles[[profile]]$scopes <- as.list(scopes)
  if (!"chatgpt.tokens.use.direct" %in% scopes) {
    # An identity-only grant still registered this client. Request plan
    # consent again only when the user explicitly signs in again.
    store$profiles[[profile]]$session <- NULL
    chatgpt_save(store)
    cli::cli_abort(c(
      "ChatGPT plan usage was not authorized.",
      i = "Run {.fn chatgpt_login} to grant access or use {.fn chat_openai} with an API key."
    ))
  }
  stopifnot(
    is_string(grant$access_token),
    is_string(grant$refresh_token),
    is.numeric(grant$expires_in)
  )
  store$profiles[[profile]]$session <- list(
    access_token = grant$access_token,
    refresh_token = grant$refresh_token,
    expires = as.numeric(Sys.time()) + grant$expires_in
  )
  chatgpt_save(store)
}

# Keep the lock from reading to saving. Each refresh token can only be
# used once, even when several R processes share the same profile.
chatgpt_cached_token <- function(profile) {
  store <- local_chatgpt_store()
  account <- store$profiles[[profile]]
  session <- account$session
  if (is.null(session)) {
    return(NULL)
  }
  if (session$expires > as.numeric(Sys.time()) + 60) {
    return(session$access_token)
  }

  metadata <- oauth_server_metadata(chatgpt_issuer)
  resp <- request(metadata$token_endpoint) |>
    req_body_form(
      grant_type = "refresh_token",
      client_id = account$client_id,
      refresh_token = session$refresh_token,
      resource = chatgpt_resource
    ) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform(verbosity = 0)
  if (resp_is_error(resp)) {
    if (identical(resp_content_type(resp), "application/json")) {
      error <- resp_body_json(resp)$error
      code <- if (is.list(error)) error$code else error
      if (
        is_string(code) &&
          code %in%
            c(
              "invalid_grant",
              "invalid_refresh_token",
              "token_expired",
              "refresh_token_expired",
              "refresh_token_invalidated",
              "refresh_token_reused"
            )
      ) {
        store$profiles[[profile]]$session <- NULL
        chatgpt_save(store)
        return(NULL)
      }
    }
    resp_check_status(resp)
  }
  grant <- resp_body_json(resp)
  chatgpt_update(store, profile, grant)
  grant$access_token
}

chatgpt_token <- function(profile) {
  token <- chatgpt_cached_token(profile)
  if (is.null(token)) {
    cli::cli_abort(c(
      "ChatGPT profile {.val {profile}} is signed out.",
      i = "Run {.code chatgpt_login({deparse1(profile)})} to sign in."
    ))
  }
  token
}

# Local storage ------------------------------------------------------------

chatgpt_registration <- function(profile) {
  # Release the file lock before waiting for consent in the browser.
  store <- local_chatgpt_store()
  if (is.null(store$host)) {
    store$host <- paste0("urn:uuid:", uuid::UUIDgenerate(use.time = FALSE))
    chatgpt_save(store)
  }
  account <- store$profiles[[profile]]
  list(
    host = store$host,
    client_id = account$client_id,
    id_token = account$id_token,
    needs_consent = !is.null(account$scopes) &&
      !"chatgpt.tokens.use.direct" %in% account$scopes
  )
}

chatgpt_path <- function() {
  file.path(tools::R_user_dir("ellmer", "config"), "chatgpt", "accounts.json")
}

# Lock a separate file because each write replaces the whole token store.
local_chatgpt_store <- function(frame = caller_env()) {
  check_installed("filelock", "to use your ChatGPT plan")
  path <- chatgpt_path()
  dir.create(
    dirname(path),
    showWarnings = FALSE,
    recursive = TRUE,
    mode = "0700"
  )
  lock <- filelock::lock(paste0(path, ".lock"))
  defer(filelock::unlock(lock), envir = frame)
  if (file.exists(path)) jsonlite::read_json(path) else list(profiles = list())
}

chatgpt_save <- function(store) {
  path <- chatgpt_path()
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp))
  if (!file.create(tmp) || !Sys.chmod(tmp, "0600")) {
    cli::cli_abort("Can't create a private file for ChatGPT credentials.")
  }
  jsonlite::write_json(store, tmp, auto_unbox = TRUE)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Can't save ChatGPT credentials.")
  }
  invisible(NULL)
}
