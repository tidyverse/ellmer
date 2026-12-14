#' @include provider-openai-compatible.R
NULL

#' Chat with a local llama.cpp server
#'
#' @description
#' `r support_badge("community")`
#'
#' To use `chat_llamacpp()` first download and install
#' [llama.cpp](https://github.com/ggml-org/llama.cpp). Then start the server
#' with a GGUF model file:
#'
#' ```bash
#' llama-server -m /path/to/model.gguf --alias my-model
#' ```
#'
#' The server names the model after its file path unless you set `--alias`.
#' The [ggruf](https://github.com/frankiethull/ggruf) package can find GGUF
#' files on your computer and start the server from R.
#'
#' Built on top of [chat_openai_compatible()].
#'
#' ## Known limitations
#'
#' * Tool calling support depends on the model.
#' * The server loads one model at a time.
#'
#' @inheritParams chat_openai
#' @param model The model to use for the chat. If `NULL` (the default), uses
#'   whichever model the llama.cpp server has loaded. Use `models_llamacpp()`
#'   to see all options.
#' @param base_url The base URL for the llama.cpp server. Defaults to
#'   `http://localhost:8080` or the `LLAMACPP_BASE_URL` environment variable.
#' @param credentials llama.cpp doesn't require credentials for local usage
#'   and in most cases you do not need to provide `credentials`.
#'
#'   However, if you're accessing a llama.cpp instance hosted behind a reverse
#'   proxy or secured endpoint that enforces bearer-token authentication, you
#'   can set the `LLAMACPP_API_KEY` environment variable or provide a callback
#'   function to `credentials`.
#' @param params Common model parameters, usually created by [params()].
#' @inherit chat_openai return
#' @family chatbots
#' @export
#' @examples
#' \dontrun{
#' chat <- chat_llamacpp()
#' chat$chat("Tell me three jokes about statisticians")
#' }
chat_llamacpp <- function(
  system_prompt = NULL,
  base_url = Sys.getenv("LLAMACPP_BASE_URL", "http://localhost:8080"),
  model = NULL,
  params = NULL,
  api_args = list(),
  echo = NULL,
  credentials = NULL,
  api_headers = character()
) {
  credentials <- llamacpp_credentials(credentials)

  if (!has_llamacpp(base_url, credentials)) {
    cli::cli_abort(c(
      "Can't find llama.cpp server at {.url {base_url}}.",
      i = "Start it with {.code llama-server -m /path/to/model.gguf}."
    ))
  }

  models <- models_llamacpp(base_url, credentials)$id

  if (is.null(model) && length(models) == 0) {
    cli::cli_abort("No models are loaded in the llama.cpp server.")
  }
  model <- set_default(model, models[[1]])

  if (!model %in% models) {
    cli::cli_abort(c(
      "Model {.val {model}} is not available in llama.cpp.",
      i = "See available models with {.run ellmer::models_llamacpp()}."
    ))
  }

  echo <- check_echo(echo)

  provider <- ProviderLlamaCpp(
    name = "llama.cpp",
    base_url = file.path(base_url, "v1"),
    credentials = credentials,
    extra_headers = api_headers
  )
  model <- Model(
    name = model,
    params = params %||% params(),
    extra_args = api_args
  )

  Chat$new(
    provider = provider,
    model = model,
    system_prompt = system_prompt,
    echo = echo
  )
}

ProviderLlamaCpp <- new_class(
  "ProviderLlamaCpp",
  parent = ProviderOpenAICompatible
)

llamacpp_credentials <- function(credentials = NULL) {
  as_credentials(
    "chat_llamacpp",
    function() Sys.getenv("LLAMACPP_API_KEY", ""),
    credentials = credentials
  )
}

method(chat_params, ProviderLlamaCpp) <- function(provider, params) {
  # https://github.com/ggml-org/llama.cpp/blob/master/tools/server/README.md
  standardise_params(
    params,
    c(
      frequency_penalty = "frequency_penalty",
      max_tokens = "max_tokens",
      presence_penalty = "presence_penalty",
      seed = "seed",
      stop = "stop_sequences",
      temperature = "temperature",
      top_k = "top_k",
      top_p = "top_p"
    )
  )
}

chat_llamacpp_test <- function(..., model = NULL, echo = "none") {
  skip_if_no_llamacpp()
  chat_llamacpp(..., model = model, echo = echo)
}

skip_if_no_llamacpp <- function() {
  if (!has_llamacpp()) {
    testthat::skip("llama.cpp server not found")
  }
}

#' @export
#' @rdname chat_llamacpp
models_llamacpp <- function(
  base_url = Sys.getenv("LLAMACPP_BASE_URL", "http://localhost:8080"),
  credentials = NULL
) {
  provider <- ProviderLlamaCpp(
    name = "llama.cpp",
    base_url = file.path(base_url, "v1"),
    credentials = llamacpp_credentials(credentials)
  )

  models_list(provider)
}

method(models_list, ProviderLlamaCpp) <- function(provider) {
  req <- base_request(provider)
  req <- req_url_path_append(req, "/models")
  json <- resp_body_json(req_perform(req))

  data.frame(
    id = map_chr(json$data, "[[", "id"),
    max_context_length = map_int(
      json$data,
      \(model) as.integer(model$meta$n_ctx %||% NA)
    )
  )
}

has_llamacpp <- function(
  base_url = Sys.getenv("LLAMACPP_BASE_URL", "http://localhost:8080"),
  credentials = llamacpp_credentials()
) {
  check_credentials(credentials)

  tryCatch(
    {
      req <- request(base_url)
      req <- ellmer_req_credentials(req, credentials(), "Authorization")
      req <- req_url_path_append(req, "/v1/models")
      # Any reply means a server is there, even an error such as the 503 that
      # llama.cpp returns while the model loads; models_llamacpp() reports it.
      req <- req_error(req, is_error = \(resp) FALSE)
      req_perform(req)
      TRUE
    },
    httr2_failure = function(cnd) FALSE
  )
}
