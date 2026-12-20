#' @include provider-openai.R
#' @include files.R
NULL

#' Chat with a model using your ChatGPT plan
#'
#' @description
#' `r support_badge("community")`
#'
#' Run [chatgpt_login()] once to sign in with ChatGPT on your computer.
#' Eligible requests use your ChatGPT plan or credits. You can
#' [manage usage](https://chatgpt.com/settings/usage) in ChatGPT.
#' For API key billing, use [chat_openai()].
#'
#' @details
#' ellmer sends the current chat history directly to OpenAI's Responses API
#' on each request. It sends `system_prompt` as instructions and includes
#' only the tools you register. You can edit the history with
#' `chat$set_turns()` and change tools with `chat$set_tools()`.
#'
#' This provider supports streaming, async chat, R tools and structured
#' data extraction. It reports token usage without a dollar cost estimate.
#' [batch_chat()], [parallel_chat()], file management and `chat$token_count()`
#' are unavailable. See OpenAI's
#' [preview limitations](https://developers.openai.com/siwc/token-sharing-open-source/preview-limitations).
#'
#' @inheritParams chat_openai
#' @inheritParams chatgpt_login
#' @param model `r param_model("gpt-6.1-terra", "chatgpt")`
#' @param params Model parameters created with [params()]. Only
#'   `reasoning_effort` is supported.
#' @returns `chat_chatgpt()` returns a [Chat] object. `models_chatgpt()` returns
#'   a data frame of model IDs, display names and context lengths.
#' @family chatbots
#' @export
#' @examples
#' \dontrun{
#' chatgpt_login()
#' models_chatgpt()
#' chat <- chat_chatgpt(model = "gpt-6.1-terra")
#' read_source <- function() "add <- function(x, y) x - y"
#' chat$register_tool(tool(read_source, "Read the R source file."))
#' chat$chat("Read the source and explain why add(2, 3) returns -1.")
#' }
chat_chatgpt <- function(
  system_prompt = NULL,
  model = NULL,
  params = NULL,
  profile = "default",
  echo = c("none", "output", "all")
) {
  model <- set_default(model, "gpt-6.1-terra")
  Chat$new(
    provider = chatgpt_provider(profile),
    model = Model(name = model, params = params %||% list()),
    system_prompt = system_prompt,
    echo = check_echo(echo)
  )
}

#' @rdname chat_chatgpt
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
    req_error(body = chatgpt_error_body)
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

# https://developers.openai.com/siwc/token-sharing-open-source/preview-limitations
method(requires_stream, ProviderChatGPT) <- function(provider) TRUE

method(chat_params, ProviderChatGPT) <- function(provider, params) {
  extra <- params$extra_args
  params$extra_args <- NULL
  standardise_params(c(params, extra), c(reasoning_effort = "reasoning_effort"))
}

method(chat_body, ProviderChatGPT) <- function(
  provider,
  model,
  stream = TRUE,
  turns = list(),
  tools = list(),
  type = NULL
) {
  if (length(turns) && is_system_turn(turns[[1]])) {
    instructions <- turns[[1]]@text
    turns <- turns[-1]
  } else {
    instructions <- NULL
  }
  body <- chat_body(
    super(provider, ProviderOpenAI),
    model,
    stream,
    turns,
    tools,
    type
  )
  body$instructions <- instructions
  body$service_tier <- NULL

  # Declare local functions in the input. Hosted tools such as web search
  # stay at the top level.
  functions <- map_lgl(body$tools, \(tool) tool$type == "function")
  if (any(functions)) {
    declaration <- list(
      type = "additional_tools",
      role = "developer",
      tools = body$tools[functions]
    )
    body$input <- c(list(declaration), body$input)
    body$tools <- if (any(!functions)) body$tools[!functions]
  }
  body
}

# A plan limit can be reported before or after the HTTP stream opens.
chatgpt_error_body <- function(resp) {
  if (identical(resp_content_type(resp), "application/json")) {
    data <- resp_body_json(resp)
    if (is_string(data$detail)) {
      return(data$detail)
    }
    if (is.list(data$error)) {
      return(chatgpt_error_message(data$error))
    }
  }
  openai_error_body(resp)
}

chatgpt_error_message <- function(error) {
  paste0(
    error$message %||% "ChatGPT request failed.",
    if (!is.null(error$code)) paste0(" (", error$code, ")"),
    if (identical(error$code, "subscription_sharing_usage_limit_exceeded")) {
      "\nManage usage at https://chatgpt.com/settings/usage."
    }
  )
}

method(stream_merge_chunks, ProviderChatGPT) <- function(
  provider,
  result,
  chunk
) {
  if (chunk$type %in% c("response.failed", "error")) {
    error <- chunk$response$error %||% chunk$error %||% chunk
    cli::cli_abort("{chatgpt_error_message(error)}")
  }
  if (chunk$type == "response.incomplete") {
    reason <- chunk$response$incomplete_details$reason %||% "unknown reason"
    cli::cli_abort("ChatGPT returned an incomplete response ({reason}).")
  }
  # For some inputs (e.g. inline files), the final event reports usage
  # but leaves output empty. Keep the items until completion is confirmed.
  if (chunk$type == "response.output_item.done") {
    result$output[[chunk$output_index + 1L]] <- chunk$item
  } else if (chunk$type == "response.completed") {
    if (!length(chunk$response$output)) {
      chunk$response$output <- result$output
    }
    return(chunk$response)
  }
  result
}

method(value_turn, ProviderChatGPT) <- function(
  provider,
  model,
  result,
  has_type = FALSE
) {
  if (!identical(result$status, "completed")) {
    cli::cli_abort("The ChatGPT stream ended before the response was complete.")
  }

  # The item ID identifies a response item. Its call ID pairs the R tool
  # request and result when we replay them in the next input.
  original <- result
  for (i in seq_along(result$output)) {
    item <- result$output[[i]]
    if (item$type == "function_call") {
      result$output[[i]]$id <- item$call_id
    }
  }
  turn <- value_turn(super(provider, ProviderOpenAI), model, result, has_type)
  turn@json <- original
  turn
}

# The plan only grants access to models and responses.
method(has_batch_support, ProviderChatGPT) <- method(
  has_batch_support,
  Provider
)
method(count_tokens, ProviderChatGPT) <- method(count_tokens, Provider)
method(file_list, ProviderChatGPT) <- method(file_list, Provider)
method(file_upload, ProviderChatGPT) <- method(file_upload, Provider)
method(file_get, ProviderChatGPT) <- method(file_get, Provider)
method(file_download, ProviderChatGPT) <- method(file_download, Provider)
method(file_delete, ProviderChatGPT) <- method(file_delete, Provider)
