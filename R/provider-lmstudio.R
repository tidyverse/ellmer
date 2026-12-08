#' @include provider-openai-compatible.R
#' @include content.R
NULL

#' Chat with a local LM Studio model
#'
#' @description
#' `r support_badge("community")`
#'
#' To use `chat_lmstudio()` first download and install
#' [LM Studio](https://lmstudio.ai). Then load a model using the LM Studio
#' GUI and start the local server. To learn more about running LM Studio
#' locally, see <https://lmstudio.ai/docs/developer/core/server>/.
#'
#' Built on top of [chat_openai_compatible()].
#'
#' @examples
#' \dontrun{
#' # https://lmstudio.ai/models/zai-org/glm-4.7-flash
#' chat <- chat_lmstudio(model = "zai-org/glm-4.7-flash")
#' chat$chat("Tell me three jokes about statisticians")
#' }
#'
#' @param base_url The base URL to the API endpoint.
#' @inheritParams chat_openai
#' @param model `r param_model(NULL, "lmstudio")`
#' @param credentials LM Studio doesn't require credentials for local usage
#'   and in most cases you do not need to provide `credentials`.
#'
#'   However, if you're accessing an LM Studio instance hosted behind a
#'   reverse proxy or secured endpoint that enforces bearer-token
#'   authentication, you can set the `LMSTUDIO_API_KEY` environment variable
#'   or provide a callback function to `credentials`.
#' @param params Common model parameters, usually created by [params()].
#'
#' @inherit chat_openai return
#'
#' @family chatbots
#' @export
chat_lmstudio <- function(
  system_prompt = NULL,
  base_url = Sys.getenv("LMSTUDIO_BASE_URL", "http://localhost:1234"),
  model,
  params = NULL,
  api_args = list(),
  echo = NULL,
  credentials = NULL,
  api_headers = character()
) {
  credentials <- lmstudio_credentials(credentials)

  if (!has_lmstudio(base_url, credentials)) {
    cli::cli_abort("Can't find locally running LM Studio.")
  }

  models <- models_lmstudio(base_url, credentials)$id

  if (missing(model)) {
    cli::cli_abort(c(
      "Must specify {.arg model}.",
      i = "Locally available models: {.str {models}}."
    ))
  } else if (!model %in% models) {
    cli::cli_abort(
      c(
        "Model {.val {model}} is not available in LM Studio.",
        i = "Download the model using the LM Studio GUI.",
        i = "See locally available models with {.run ellmer::models_lmstudio()}."
      )
    )
  }

  echo <- check_echo(echo)

  params <- params %||% params()

  provider <- ProviderLMStudio(
    name = "LM Studio",
    base_url = file.path(base_url, "v1"),
    credentials = credentials,
    extra_headers = api_headers,
    strict = FALSE
  )
  model <- Model(name = model, params = params, extra_args = api_args)

  Chat$new(
    provider = provider,
    model = model,
    system_prompt = system_prompt,
    echo = echo
  )
}

ProviderLMStudio <- new_class(
  "ProviderLMStudio",
  parent = ProviderOpenAICompatible
)

lmstudio_credentials <- function(credentials = NULL) {
  as_credentials(
    "chat_lmstudio",
    function() Sys.getenv("LMSTUDIO_API_KEY", ""),
    credentials = credentials
  )
}

method(chat_params, ProviderLMStudio) <- function(provider, params) {
  # https://lmstudio.ai/docs/developer/openai-compat/chat-completions#supported-payload-parameters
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

chat_lmstudio_test <- function(..., model = NULL, echo = "none") {
  skip_if_no_lmstudio()
  if (is.null(model)) {
    models <- models_lmstudio()$id
    if (length(models) == 0) {
      testthat::skip("No models loaded in LM Studio")
    }
    models <- union(
      # Prefer gemma4 or glm-4.7-flash if they're available
      intersect(c("google/gemma-4-26b-a4b", "zai-org/glm-4.7-flash"), models),
      models
    )
    model <- models[[1]]
  }
  chat_lmstudio(..., model = model, echo = echo)
}

skip_if_no_lmstudio <- function() {
  if (!has_lmstudio()) {
    testthat::skip("LM Studio not found")
  }
}

#' @export
#' @rdname chat_lmstudio
models_lmstudio <- function(
  base_url = "http://localhost:1234",
  credentials = NULL
) {
  credentials <- as_credentials(
    "models_lmstudio",
    function() Sys.getenv("LMSTUDIO_API_KEY", ""),
    credentials = credentials
  )

  provider <- ProviderLMStudio(
    name = "LM Studio",
    base_url = file.path(base_url, "v1"),
    credentials = credentials
  )

  models_list(provider)
}

method(models_list, ProviderLMStudio) <- function(provider) {
  base_url <- sub("/v1$", "", provider@base_url)

  req <- request(base_url)
  req <- ellmer_req_credentials(req, provider@credentials(), "Authorization")
  req <- req_url_path_append(req, "/v1/models")
  resp <- req_perform(req)
  json <- resp_body_json(resp)

  id <- map_chr(json$data, "[[", "id")

  data.frame(
    id = id,
    max_context_length = lmstudio_max_context_lengths(
      base_url,
      id,
      provider@credentials
    )
  )
}

lmstudio_max_context_lengths <- function(
  base_url,
  ids,
  credentials = lmstudio_credentials()
) {
  req <- request(base_url)
  req <- ellmer_req_credentials(req, credentials(), "Authorization")
  req <- req_url_path_append(req, "/api/v1/models")

  json <- tryCatch(resp_body_json(req_perform(req)), error = function(cnd) NULL)

  keys <- map_chr(json$models, \(model) model[["key"]] %||% NA_character_)
  limits <- map_token_limit(json$models, "max_context_length")
  limits[match(ids, keys)]
}

has_lmstudio <- function(
  base_url = "http://localhost:1234",
  credentials = lmstudio_credentials()
) {
  check_credentials(credentials)

  tryCatch(
    {
      req <- request(base_url)
      req <- ellmer_req_credentials(req, credentials(), "Authorization")
      req <- req_url_path_append(req, "/v1/models")
      req_perform(req)
      TRUE
    },
    httr2_error = function(cnd) FALSE
  )
}
