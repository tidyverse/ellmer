#' @include provider-openai.R
NULL

#' List models available with your ChatGPT plan
#'
#' @inheritParams chatgpt_login
#' @return A data frame of model IDs, display names and context lengths.
#' @export
models_chatgpt <- function(profile = "default") {
  models_list(chatgpt_provider(profile))
}

ProviderChatGPT <- new_class(
  "ProviderChatGPT",
  parent = ProviderOpenAI,
  properties = list(profile = prop_string())
)

chatgpt_provider <- function(profile) {
  check_string(profile, allow_empty = FALSE)
  ProviderChatGPT(
    name = "ChatGPT",
    base_url = chatgpt_resource,
    profile = profile,
    strict = TRUE
  )
}

# Resolve the profile on each request. No bearer token travels with a
# serialized Chat, and OPENAI_BASE_URL cannot redirect plan credentials.
method(base_request, ProviderChatGPT) <- function(provider) {
  request(chatgpt_resource) |>
    req_auth_bearer_token(chatgpt_token(provider@profile)) |>
    ellmer_req_user_agent() |>
    ellmer_req_robustify(is_transient = \(resp) resp_status(resp) == 503) |>
    req_error(body = openai_error_body)
}

method(models_list, ProviderChatGPT) <- function(provider) {
  data <- base_request(provider) |>
    req_url_path_append("models") |>
    req_perform() |>
    resp_body_json()
  models <- keep(data$models, \(x) identical(x$visibility, "list"))
  data.frame(
    id = map_chr(models, "[[", "slug"),
    display_name = map_chr(models, "[[", "display_name"),
    max_context_length = map_token_limit(models, "context_window")
  )
}
