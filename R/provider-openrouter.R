#' @include provider-openai-compatible.R
NULL

#' Chat with one of the many models hosted on OpenRouter
#'
#' @description
#' `r support_badge("community")`
#'
#' Sign up at <https://openrouter.ai>.
#'
#' Support for features depends on the underlying model that you use; see
#' <https://openrouter.ai/models> for details. Use [models_openrouter()]
#' to list the available models along with their advertised token prices.
#'
#' ## Authentication
#'
#' If the `OPENROUTER_API_KEY` environment variable is set, `chat_openrouter()`
#' uses it. Otherwise, the first time you use it in an interactive session,
#' your browser will open so you can log in to OpenRouter and authorize ellmer.
#' In a hosted session, such as Posit Workbench, OpenRouter can't send you
#' back to R, so you'll be asked to paste in the code it shows you instead.
#' The resulting key is cached on disk (see [httr2::oauth_cache_path()]), so
#' you should only need to do this once per machine. You can see and revoke the
#' key at <https://openrouter.ai/keys>; if you revoke it, you'll be asked to
#' log in again the next time you use `chat_openrouter()`.
#'
#' @section Cost reporting:
#' OpenRouter's reported request cost is used when available, including zero.
#' If no valid charge is reported, ellmer estimates from advertised token
#' rates when both prompt and completion counts and the required rates are
#' available. Otherwise, the cost is unknown (`NA`), not zero.
#'
#' Estimates cover token rates only and may differ from the final routed
#' charge. Rates are cached for the session and may become stale. The first
#' fallback lookup is synchronous and may pause even an asynchronous chat. See
#' the [OpenRouter usage accounting documentation](https://openrouter.ai/docs/cookbook/administration/usage-accounting).
#'
#' An unknown turn cost makes cumulative chat and model totals unknown, while
#' known individual turn costs remain available. With a provider key configured
#' in OpenRouter (BYOK), the reported cost is OpenRouter's charge; the provider
#' may bill you separately.
#'
#' @export
#' @family chatbots
#' @param api_key `r lifecycle::badge("deprecated")` Use `credentials` instead.
#' @param credentials A zero-argument function that returns the credentials
#'   to use in place of `OPENROUTER_API_KEY` or the default browser login,
#'   either as a string, a named list of headers, or a function that modifies
#'   the request. You should not usually need to set this.
#' @param model `r param_model("gpt-6.1-terra")`
#' @param params Common model parameters, usually created by [params()].
#' @inheritParams chat_openai
#' @inheritParams chat_openai_compatible
#' @return `chat_openrouter()` returns a [Chat] object. `models_openrouter()`
#'   returns a data frame with one row per model, with its `id`, `created_at`,
#'   human-readable `name`, and `max_context_length`, plus the `cached_input`,
#'   `input`, and `output` prices OpenRouter advertises, in US dollars per
#'   million tokens. An `NA` price means that specific rate is unknown, e.g.
#'   because the model's cost is set by the underlying provider at request
#'   time; genuinely free models report `0`.

#' @examples
#' \dontrun{
#' chat <- chat_openrouter()
#' chat$chat("Tell me three jokes about statisticians")
#' }
chat_openrouter <- function(
  system_prompt = NULL,
  api_key = NULL,
  credentials = NULL,
  model = NULL,
  params = NULL,
  api_args = list(),
  echo = c("none", "output", "all"),
  api_headers = character(),
  strict = FALSE
) {
  model <- set_default(model, "gpt-6.1-terra")
  echo <- check_echo(echo)

  credentials <- as_credentials(
    "chat_openrouter",
    default_openrouter_credentials(),
    credentials = credentials,
    api_key = api_key
  )

  params <- params %||% params()

  provider <- ProviderOpenRouter(
    name = "OpenRouter",
    base_url = "https://openrouter.ai/api/v1",
    credentials = credentials,
    extra_headers = api_headers,
    preserve_thinking = TRUE,
    strict = strict
  )
  model <- Model(name = model, params = params, extra_args = api_args)
  Chat$new(
    provider = provider,
    model = model,
    system_prompt = system_prompt,
    echo = echo
  )
}

chat_openrouter_test <- function(..., echo = "none") {
  chat_openrouter(..., model = "openai/gpt-4o-mini-2024-07-18", echo = echo)
}

#' @rdname chat_openrouter
#' @export
#' @param base_url The base URL of the OpenRouter API. The `/models`
#'   endpoint used by `models_openrouter()` is public, so no credentials
#'   are required.
models_openrouter <- function(base_url = "https://openrouter.ai/api/v1") {
  check_string(base_url)

  # https://openrouter.ai/docs/models: the /models endpoint is public, so
  # use empty credentials rather than looking up OPENROUTER_API_KEY.
  provider <- ProviderOpenRouter(
    name = "OpenRouter",
    base_url = base_url,
    credentials = function() list()
  )

  models_list(provider)
}

ProviderOpenRouter <- new_class(
  "ProviderOpenRouter",
  parent = ProviderOpenAICompatible,
)

method(chat_body, ProviderOpenRouter) <- function(
  provider,
  model,
  stream = TRUE,
  turns = list(),
  tools = list(),
  type = NULL
) {
  body <- chat_body(
    super(provider, ProviderOpenAICompatible),
    model = model,
    stream = stream,
    turns = turns,
    tools = tools,
    type = type
  )

  # OpenRouter treats a missing `strict` as `TRUE` for OpenAI models, which
  # rejects schemas with optional properties, so always send it (#1222).
  if (!is.null(type)) {
    body$response_format$json_schema$strict <- provider@strict
  }

  body
}

method(chat_params, ProviderOpenRouter) <- function(provider, params) {
  # https://openrouter.ai/docs/api-reference/parameters
  standardise_params(
    params,
    c(
      temperature = "temperature",
      top_p = "top_p",
      top_k = "top_k",
      frequency_penalty = "frequency_penalty",
      presence_penalty = "presence_penalty",
      seed = "seed",
      max_tokens = "max_tokens",
      logprobs = "log_probs",
      stop = "stop_sequences"
    )
  )
}

# Authentication ---------------------------------------------------------------

default_openrouter_credentials <- function(error_call = caller_env()) {
  if (key_exists("OPENROUTER_API_KEY")) {
    return(\() key_get("OPENROUTER_API_KEY"))
  }

  # A key obtained by logging in is cached on disk, so a non-interactive
  # session on the same machine (e.g. Rscript or a render) can reuse it
  # without being able to log in.
  client <- openrouter_oauth_client()
  if (is_interactive() || openrouter_oauth_has_cache(client)) {
    checked <- FALSE
    return(function() {
      # The cached key never expires, so httr2 would replay a revoked one
      # forever. Check it with OpenRouter once per chat object instead, and
      # clear it so the user is logged in again.
      if (!checked && openrouter_oauth_has_cache(client)) {
        cached <- oauth_token_cached(
          client,
          openrouter_oauth_flow,
          cache_disk = TRUE
        )
        if (openrouter_key_is_valid(cached$access_token)) {
          # httr2 deletes cache files untouched for 30 days when it loads, and
          # only rewrites a file when it refreshes an expired token, so mark
          # the key as used ourselves.
          Sys.setFileTime(openrouter_oauth_cache_files(client), Sys.time())
        } else {
          openrouter_oauth_reset()
          if (!is_interactive()) {
            cli::cli_abort(
              c(
                "Your saved OpenRouter login is no longer valid.",
                i = "Call {.fn chat_openrouter} in an interactive session to log in again."
              ),
              call = NULL
            )
          }
          cli::cli_inform(
            "Your saved OpenRouter login is no longer valid; logging in again."
          )
        }
      }
      checked <<- TRUE
      token <- oauth_token_cached(
        client,
        openrouter_oauth_flow,
        cache_disk = TRUE
      )
      token$access_token
    })
  }

  if (is_testing()) {
    testthat::skip("OPENROUTER_API_KEY env var is not configured")
  }
  cli::cli_abort(
    c(
      "No OpenRouter credentials are available.",
      i = "Set {.envvar OPENROUTER_API_KEY}, or call {.fn chat_openrouter} in an interactive session to log in."
    ),
    call = error_call
  )
}

openrouter_oauth_client <- function() {
  oauth_client(
    id = "ellmer",
    # Required by oauth_client(), but unused: openrouter_oauth_flow() does its
    # own exchange and the key never needs refreshing.
    token_url = "https://openrouter.ai/api/v1/auth/keys",
    name = "ellmer-openrouter"
  )
}

openrouter_oauth_cache_files <- function(client) {
  dir(
    file.path(oauth_cache_path(), client$name),
    pattern = "-token\\.rds\\.enc$",
    full.names = TRUE
  )
}

openrouter_oauth_has_cache <- function(client) {
  length(openrouter_oauth_cache_files(client)) > 0
}

openrouter_oauth_reset <- function() {
  httr2::oauth_cache_clear(openrouter_oauth_client(), cache_disk = TRUE)
}

openrouter_key_is_valid <- function(key) {
  req <- request("https://openrouter.ai/api/v1/auth/key")
  req <- req_auth_bearer_token(req, key)
  req <- ellmer_req_user_agent(req)
  req <- req_error(req, is_error = \(resp) FALSE)
  resp_status(req_perform(req)) != 401
}

# OpenRouter's login is PKCE-shaped but isn't standard OAuth 2.0: there's no
# client registration or scopes, and the code is exchanged for a long-lived
# API key rather than an access token. So we assemble the flow from httr2's
# building blocks rather than using req_oauth_auth_code(), and wrap the key as
# a token without an expiry so httr2 caches it but never tries to refresh it.
# https://openrouter.ai/docs/guides/overview/auth/oauth
openrouter_oauth_flow <- function(client, headless = is_hosted_session()) {
  pkce <- oauth_flow_auth_code_pkce()

  if (headless) {
    # Without a callback_url OpenRouter shows the code on screen instead.
    utils::browseURL(openrouter_auth_url(pkce))
    code <- trimws(readline("Enter the code shown by OpenRouter: "))
  } else {
    check_installed("httpuv", "for browser-based authentication")
    redirect_uri <- openrouter_redirect_uri()
    # Any unguessable string will do for `state`; reuse the PKCE generator.
    state <- oauth_flow_auth_code_pkce()$verifier
    utils::browseURL(openrouter_auth_url(pkce, state, redirect_uri))
    query <- oauth_flow_auth_code_listen(redirect_uri)
    code <- oauth_flow_auth_code_parse(query, state)
  }

  openrouter_exchange_code(code, pkce$verifier)
}

# httr2's default redirect uri has no port; pick a free one like its own flow
# does so the listener and the callback agree.
openrouter_redirect_uri <- function() {
  redirect_uri <- oauth_redirect_uri()
  if (is.null(url_parse(redirect_uri)$port)) {
    redirect_uri <- url_modify(redirect_uri, port = httpuv::randomPort())
  }
  redirect_uri
}

openrouter_auth_url <- function(pkce, state = NULL, callback_url = NULL) {
  url_modify_query(
    "https://openrouter.ai/auth",
    callback_url = callback_url,
    code_challenge = pkce$challenge,
    code_challenge_method = pkce$method,
    key_label = "ellmer",
    state = state
  )
}

openrouter_exchange_code <- function(code, verifier) {
  req <- request("https://openrouter.ai/api/v1/auth/keys")
  req <- req_body_json(
    req,
    list(
      code = code,
      code_verifier = verifier,
      code_challenge_method = "S256"
    )
  )
  req <- ellmer_req_user_agent(req)
  # OpenRouter's auth errors use the same {error: {message}} shape as its API.
  req <- req_error(req, body = openai_error_body)
  resp <- req_perform(req)

  oauth_token(access_token = resp_body_json(resp)$key)
}

method(base_request, ProviderOpenRouter) <- function(provider) {
  req <- base_request(super(provider, ProviderOpenAICompatible))
  # https://openrouter.ai/docs/api-keys
  req <- req_headers(
    req,
    `HTTP-Referer` = "https://ellmer.tidyverse.org",
    `X-Title` = "ellmer"
  )

  req
}

method(value_turn, ProviderOpenRouter) <- function(
  provider,
  model,
  result,
  has_type = FALSE
) {
  # https://openrouter.ai/docs/errors
  check_openrouter_error(result$error)

  turn <- value_turn(
    super(provider, ProviderOpenAICompatible),
    model = model,
    result = result,
    has_type = has_type
  )

  # Reported charges take precedence over static token-rate estimates;
  # a missing or invalid charge is estimated from session-cached
  # advertised rates when usage reports usable token counts.
  turn@cost <- openrouter_actual_cost(result$usage$cost)
  if (is.na(turn@cost)) {
    turn@cost <- openrouter_estimate_cost(model@name, turn@tokens, result$usage)
  }

  turn
}

openrouter_actual_cost <- function(cost) {
  if (is.numeric(cost) && length(cost) == 1 && is.finite(cost)) {
    dollars(cost)
  } else {
    dollars(NA_real_)
  }
}

# Session-cached cost fallback ---------------------------------------------
#
# One lazy, session-wide table of the rates OpenRouter advertises backs all
# missing-charge estimates: the first eligible turn fetches it once, later
# turns for any model reuse it, and failed attempts are latched too so an
# outage can't trigger repeated lookups. Explicit models_openrouter() calls
# stay fresh and never read or write this cache.
openrouter_models_cache_factory <- function() {
  loaded <- FALSE
  models <- NULL
  function() {
    if (!loaded) {
      loaded <<- TRUE
      # The fallback runs after a completed reply, so an inherited long or
      # retrying transport could hang it: bound this lookup to at most five
      # seconds and one attempt (a shorter caller timeout stays shorter).
      # Scoped to this call, whatever its outcome.
      rlang::local_options(
        ellmer_timeout_s = min(getOption("ellmer_timeout_s", 5), 5),
        ellmer_max_tries = 1
      )
      models <<- tryCatch(models_openrouter(), error = function(cnd) NULL)
    }
    models
  }
}

openrouter_models_cache <- openrouter_models_cache_factory()

# A missing or invalid reported charge can be estimated from advertised
# rates, but only when usage reports both token counts: the parent token
# parsing substitutes zeros for absent counts, and a fabricated
# zero-dollar estimate is worse than an unknown cost.
openrouter_estimate_cost <- function(model, tokens, usage) {
  if (is.null(usage$prompt_tokens) || is.null(usage$completion_tokens)) {
    return(dollars(NA_real_))
  }

  models <- openrouter_models_cache()
  if (is.null(models)) {
    # The lookup failed earlier in this session; don't try again
    return(dollars(NA_real_))
  }

  i <- match(model, models$id)
  if (is.na(i)) {
    return(dollars(NA_real_))
  }

  # Advertised rates are USD per million tokens; a rate is required only
  # for token categories that were actually used.
  dollars(sum(
    openrouter_token_cost(tokens[["input"]], models$input[[i]]),
    openrouter_token_cost(tokens[["output"]], models$output[[i]]),
    openrouter_token_cost(tokens[["cached_input"]], models$cached_input[[i]])
  ))
}

openrouter_token_cost <- function(tokens, rate) {
  if (tokens == 0) {
    0
  } else if (is.na(rate)) {
    NA_real_
  } else {
    tokens * rate / 1e6
  }
}

method(stream_parse, ProviderOpenRouter) <- function(provider, event) {
  if (is.null(event) || identical(event$data, "[DONE]")) {
    return(NULL)
  }

  result <- jsonlite::parse_json(event$data)
  check_openrouter_error(result$error)
  result
}

check_openrouter_error <- function(error, call = caller_env()) {
  if (is.null(error)) {
    return()
  }
  message <- error$message
  if (is.null(error$metadata$raw$data)) {
    details <- NULL
  } else {
    details <- prettify(error$metadata$raw$data)
    # don't line wrap
    details <- gsub(" ", "\u00a0", details, fixed = TRUE)
  }

  abort(
    c(message, i = if (!is.null(details)) details),
    call = call
  )
}

method(chat_resp_stream, ProviderOpenRouter) <- function(provider, resp) {
  repeat {
    event <- resp_stream_sse(resp)
    if (is.null(event)) {
      break
    }

    # https://openrouter.ai/docs/responses#sse-streaming-comments
    if (!identical(event$data, character())) {
      break
    }
    Sys.sleep(0.1)
  }

  event
}

method(as_json, list(ProviderOpenRouter, ContentText)) <- function(
  provider,
  x,
  ...
) {
  if (identical(x@text, "")) {
    # Tool call requests can include a Content with empty text,
    # but it doesn't like it if you send this back
    NULL
  } else {
    list(type = "text", text = x@text)
  }
}

# Models -----------------------------------------------------------------

# Unlike the OpenAI-compatible listing, OpenRouter's /models response has
# no `owned_by` and reports per-token prices in its own `pricing` object,
# so parse it directly rather than matching against the static price
# snapshot.
method(models_list, ProviderOpenRouter) <- function(provider) {
  req <- base_request(provider)
  req <- req_url_path_append(req, "/models")
  resp <- req_perform(req)

  json <- resp_body_json(resp)
  models <- json$data %||% list()

  df <- data.frame(
    id = map_chr(models, \(x) x$id %||% NA_character_),
    created_at = as.Date(
      .POSIXct(
        map_dbl(models, \(x) {
          x$created %||% NA_real_
        })
      )
    ),
    name = map_chr(models, \(x) x$name %||% NA_character_),
    max_context_length = map_int(models, \(x) {
      as.integer(x$context_length %||% NA_integer_)
    })
  )
  df <- cbind(
    df,
    cached_input = map_dbl(models, \(x) {
      openrouter_rate(x$pricing$input_cache_read)
    }),
    input = map_dbl(models, \(x) openrouter_rate(x$pricing$prompt)),
    output = map_dbl(models, \(x) openrouter_rate(x$pricing$completion))
  )
  df[order(-xtfrm(df$created_at)), ]
}

# OpenRouter reports prices as strings in USD per token, and uses "-1" as
# a sentinel for models priced by the underlying provider at request time.
# Treat those, along with missing rates, as unknown; keep genuine zeros.
openrouter_rate <- function(rate) {
  if (
    length(rate) != 1L ||
      !(is.numeric(rate) || is.character(rate)) ||
      is.na(rate)
  ) {
    return(NA_real_)
  }

  out <- suppressWarnings(as.numeric(rate))
  if (is.na(out) || !is.finite(out) || out < 0) {
    return(NA_real_)
  }

  round(out * 1e6, digits = 6)
}
