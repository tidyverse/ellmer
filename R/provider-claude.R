#' @include provider.R
#' @include content.R
#' @include turns.R
#' @include tools-def.R
NULL

#' Chat with an Anthropic Claude model
#'
#' @description
#' `r support_badge("official")`
#'
#' [Anthropic](https://www.anthropic.com) provides a number of chat based models
#' under the [Claude](https://claude.com/product/overview) moniker. Note that a
#' Claude Pro membership does not give you the ability to call models via the
#' API; instead, you will need to sign up (and pay for) a
#' [developer account](https://platform.claude.com/).
#'
#' # Caching
#'
#' Caching with Claude is a bit more complicated than other providers but we
#' believe that on average it will save you both money and time, so we have
#' enabled it by default. With other providers, like OpenAI and Google,
#' you only pay for cache reads, which cost 10% of the normal price. With
#' Claude, you also pay for cache writes, which cost 125% of the normal price
#' for 5 minute caching and 200% of the normal price for 1 hour caching.
#'
#' How does this affect the total cost of a conversation? Imagine the first
#' turn sends 1000 input tokens and receives 200 output tokens. The second
#' turn must first send both the input and output from the previous turn
#' (1200 tokens). It then sends a further 1000 tokens and receives 200 tokens
#' back.
#'
#' To compare the prices of these two approaches we can ignore the cost of
#' output tokens, because they are the same for both. How much will the input
#' tokens cost? If we don't use caching, we send 1000 tokens in the first turn
#' and 2200 (1000 + 200 + 1000) tokens in the second turn for a total of 3200
#' tokens. If we use caching, we'll send (the equivalent of) 1000 * 1.25 = 1250
#' tokens in the first turn. In the second turn, 1000 of the input tokens will
#' be cached so the total cost is 1000 * 0.1 + (200 + 1000) * 1.25 = 1600
#' tokens. That makes a total of 2850 tokens, i.e. 11% fewer tokens,
#' decreasing the overall cost.
#'
#' Obviously, the details will vary from conversation to conversation, but
#' if you have a large system prompt that you re-use many times you should
#' expect to see larger savings. You can see exactly how many input and
#' cache input tokens each turn uses, along with the total cost,
#' with `chat$get_tokens()`. If you don't see savings for your use case, you can
#' suppress caching with `cache = "none"`.
#'
#' I know this is already quite complicated, but there's one final wrinkle:
#' Claude will only cache longer prompts, with caching requiring at least
#' 1024-4096 tokens, depending on the model. So don't be surprised it if you
#' don't see any differences with caching if you have a short prompt.
#'
#' See all the details at
#' <https://docs.claude.com/en/docs/build-with-claude/prompt-caching>.
#'
#' @inheritParams chat_openai
#' @inherit chat_openai return
#' @param model `r param_model("claude-sonnet-5-5", "anthropic")`
#' @param api_key `r lifecycle::badge("deprecated")` Use `credentials` instead.
#' @param credentials `r api_key_param("ANTHROPIC_API_KEY")`
#' @param base_url The base URL to the endpoint; the default is the
#'   `ANTHROPIC_BASE_URL` environment variable if set, and Claude's public
#'   API otherwise.
#' @param cache How long to cache inputs? Defaults to "5m" (five minutes).
#'   Set to "none" to disable caching or "1h" to cache for one hour.
#'
#'   See details below.
#' @param beta_headers Optionally, a character vector of beta headers to opt-in
#'   claude features that are still in beta.
#' @param api_headers Named character vector of arbitrary extra headers appended
#'   to every chat API call.
#' @family chatbots
#' @export
#' @examples
#' \dontshow{ellmer:::vcr_example_start("chat_anthropic")}
#' chat <- chat_anthropic()
#' chat$chat("Tell me three jokes about statisticians")
#' \dontshow{ellmer:::vcr_example_end()}
chat_anthropic <- function(
  system_prompt = NULL,
  params = NULL,
  model = NULL,
  cache = c("5m", "1h", "none"),
  api_args = list(),
  base_url = NULL,
  beta_headers = character(),
  api_key = NULL,
  credentials = NULL,
  api_headers = character(),
  echo = NULL
) {
  echo <- check_echo(echo)
  base_url <- base_url %||% anthropic_base_url()

  model <- set_default(model, "claude-sonnet-5-5")
  cache <- arg_match(cache)

  credentials <- as_credentials(
    "chat_anthropic",
    function() anthropic_key(),
    credentials = credentials,
    api_key = api_key
  )

  provider <- ProviderAnthropic(
    name = "Anthropic",
    base_url = base_url,
    extra_headers = api_headers,
    beta_headers = beta_headers,
    credentials = credentials,
    cache = cache
  )
  model_obj <- Model(
    name = model,
    params = params %||% params(),
    extra_args = api_args
  )
  Chat$new(
    provider = provider,
    model = model_obj,
    system_prompt = system_prompt,
    echo = echo
  )
}

#' @rdname chat_anthropic
#' @export
chat_claude <- chat_anthropic

chat_anthropic_test <- function(
  ...,
  model = "claude-sonnet-5-5",
  params = NULL,
  echo = "none"
) {
  params <- params %||% params()

  chat_anthropic(model = model, params = params, ..., echo = echo)
}

ProviderAnthropic <- new_class(
  "ProviderAnthropic",
  parent = Provider,
  properties = list(
    beta_headers = class_character,
    cache = prop_string()
  )
)

# Match the official Anthropic SDKs, which read ANTHROPIC_BASE_URL
anthropic_base_url <- function() {
  base_url <- Sys.getenv("ANTHROPIC_BASE_URL")
  if (identical(base_url, "")) {
    return("https://api.anthropic.com/v1")
  }
  base_url <- sub("/+$", "", base_url)
  if (endsWith(base_url, "/v1")) {
    base_url
  } else {
    paste0(base_url, "/v1")
  }
}

anthropic_key <- function() {
  key_get("ANTHROPIC_API_KEY")
}
anthropic_key_exists <- function() {
  key_exists("ANTHROPIC_API_KEY")
}

method(base_request, ProviderAnthropic) <- function(provider) {
  req <- request(provider@base_url)
  # <https://docs.anthropic.com/en/api/versioning>
  req <- req_headers(req, `anthropic-version` = "2023-06-01")
  # <https://docs.anthropic.com/en/api/getting-started#authentication>
  req <- ellmer_req_credentials(req, provider@credentials(), "x-api-key")

  # <https://docs.anthropic.com/en/api/rate-limits>
  # <https://docs.anthropic.com/en/api/errors#http-errors>
  req <- ellmer_req_robustify(req, is_transient = function(resp) {
    resp_status(resp) %in% c(429, 503, 529)
  })

  if (length(provider@beta_headers) > 0) {
    req <- req_headers(req, `anthropic-beta` = provider@beta_headers)
  }

  req <- base_request_error(provider, req)

  req
}

method(base_request_error, ProviderAnthropic) <- function(provider, req) {
  req_error(req, body = anthropic_error_body)
}

# <https://docs.anthropic.com/en/api/errors>
anthropic_error_body <- function(resp) {
  if (identical(resp_content_type(resp), "application/json")) {
    json <- resp_body_json(resp)
    if (!is.null(json$error)) {
      paste0(json$error$message, " [", json$error$type, "]")
    }
  }
}


# https://docs.anthropic.com/en/api/messages
method(chat_path, ProviderAnthropic) <- function(provider) {
  "messages"
}
method(chat_body, ProviderAnthropic) <- function(
  provider,
  model,
  stream = TRUE,
  turns = list(),
  tools = list(),
  type = NULL
) {
  if (length(turns) >= 1 && is_system_turn(turns[[1]])) {
    system <- list(list(type = "text", text = turns[[1]]@text))
    # Always cache system prompt
    system[[1]]$cache_control <- cache_control(provider)
  } else {
    system <- NULL
  }

  is_last <- seq_along(turns) == length(turns)
  messages <- compact(map2(turns, is_last, function(turn, is_last) {
    as_json(provider, turn, is_last = is_last)
  }))

  if (!is.null(type)) {
    if (
      has_claude_structured_output(model@name) &&
        !type_has_additional_properties(type)
    ) {
      output_config <- list(
        format = list(
          type = "json_schema",
          schema = as_json(provider, type)
        )
      )
      tool_choice <- NULL
    } else {
      tool_def <- structured_output_tool(provider, type)
      tools[[tool_def@name]] <- tool_def
      tool_choice <- list(type = "tool", name = tool_def@name)
      output_config <- NULL
    }
  } else {
    tool_choice <- NULL
    output_config <- NULL
  }
  tools <- chat_body_tools(provider, tools)

  params <- chat_params(provider, model@params)

  if (has_name(params, "reasoning_effort")) {
    thinking <- list(type = "adaptive")
    output_config <- modify_list(
      output_config,
      list(effort = params$reasoning_effort)
    )
    params$reasoning_effort <- NULL
  } else if (has_name(params, "budget_tokens")) {
    thinking <- list(
      type = "enabled",
      budget_tokens = params$budget_tokens
    )
    params$budget_tokens <- NULL
  } else {
    thinking <- NULL
  }

  compact(list2(
    model = model@name,
    system = system,
    messages = messages,
    stream = stream,
    tools = tools,
    tool_choice = tool_choice,
    thinking = thinking,
    output_config = output_config,
    !!!params
  ))
}

method(chat_params, ProviderAnthropic) <- function(provider, params) {
  params <- standardise_params(
    params,
    c(
      temperature = "temperature",
      top_p = "top_p",
      top_k = "top_k",
      max_tokens = "max_tokens",
      stop_sequences = "stop_sequences",
      budget_tokens = "reasoning_tokens",
      reasoning_effort = "reasoning_effort"
    )
  )

  # Unlike other providers, Claude requires that this be set
  params$max_tokens <- params$max_tokens %||% 32000

  params$stop_sequences <- as.list(params$stop_sequences)

  params
}

# Claude -> ellmer --------------------------------------------------------------

method(stream_parse, ProviderAnthropic) <- function(provider, event) {
  if (is.null(event)) {
    cli::cli_abort("Connection closed unexpectedly")
  }

  data <- jsonlite::parse_json(event$data)
  if (identical(data$type, "message_stop")) {
    return(NULL)
  }

  data
}
method(stream_content, ProviderAnthropic) <- function(
  provider,
  event,
  completion = NULL
) {
  stream_content_with_turns(provider, event, completion)
}
method(stream_content_with_turns, ProviderAnthropic) <- function(
  provider,
  event,
  completion = NULL,
  turns = list()
) {
  if (event$type == "content_block_delta") {
    if (identical(event$delta$type, "thinking_delta")) {
      return(list(ContentThinking(event$delta$thinking)))
    }
    text <- event$delta$text
    if (is.null(text)) {
      return(list())
    }
    return(list(ContentText(text)))
  }
  if (event$type == "content_block_start") {
    block <- event$content_block
    if (identical(block$type, "web_search_tool_result")) {
      return(list(anthropic_search_result(block)))
    }
    if (identical(block$type, "web_fetch_tool_result")) {
      return(list(anthropic_fetch_result(block)))
    }
  }
  if (event$type == "content_block_stop" && !is.null(completion)) {
    block <- completion$content[[event$index + 1L]]
    if (identical(block$type, "text")) {
      return(anthropic_citations(
        block,
        document_sources = anthropic_document_sources(
          provider,
          turns,
          completion$content
        )
      ))
    }
    if (identical(block$type, "server_tool_use")) {
      request <- anthropic_server_tool_request(block)
      return(if (is.null(request)) list() else list(request))
    }
  }
  list()
}
method(stream_merge_chunks, ProviderAnthropic) <- function(
  provider,
  result,
  chunk
) {
  if (chunk$type == "ping") {
    # nothing to do
  } else if (chunk$type == "message_start") {
    result <- chunk$message
  } else if (chunk$type == "content_block_start") {
    result$content[[chunk$index + 1L]] <- chunk$content_block
  } else if (chunk$type == "content_block_delta") {
    # https://docs.anthropic.com/en/api/messages-streaming#delta-types
    i <- chunk$index + 1L

    if (chunk$delta$type == "text_delta") {
      paste(result$content[[i]]$text) <- chunk$delta$text
    } else if (chunk$delta$type == "input_json_delta") {
      if (chunk$delta$partial_json != "") {
        # See issue #228 about partial_json sometimes being ""
        paste(result$content[[i]]$input) <- chunk$delta$partial_json
      }
    } else if (chunk$delta$type == "thinking_delta") {
      paste(result$content[[i]]$thinking) <- chunk$delta$thinking
    } else if (chunk$delta$type == "signature_delta") {
      paste(result$content[[i]]$signature) <- chunk$delta$signature
    } else if (chunk$delta$type == "citations_delta") {
      # https://docs.claude.com/en/docs/build-with-claude/citations#streaming-support
      result$content[[i]]$citations <- c(
        result$content[[i]]$citations,
        list(chunk$delta$citation)
      )
    } else {
      cli::cli_inform(c("!" = "Unknown delta type {.str {chunk$delta$type}}."))
    }
  } else if (chunk$type == "content_block_stop") {
    # nothing to do
  } else if (chunk$type == "message_delta") {
    result$stop_reason <- chunk$delta$stop_reason
    result$stop_sequence <- chunk$delta$stop_sequence
    # `message_delta` usage is cumulative, and for server tools its input and
    # cache counts can exceed those reported by `message_start`.
    result$usage <- modify_list(result$usage, compact(chunk$usage))
  } else if (chunk$type == "error") {
    if (chunk$error$type == "overloaded_error") {
      # https://docs.anthropic.com/en/api/messages-streaming#error-events
      # TODO: track number of retries
      wait <- backoff_default(1)
      Sys.sleep(wait)
    } else {
      cli::cli_abort("{chunk$error$message}")
    }
  } else {
    cli::cli_inform(c("!" = "Unknown chunk type {.str {chunk$type}}."))
  }
  result
}

method(value_tokens, ProviderAnthropic) <- function(provider, json) {
  usage <- json$usage
  tokens(
    input = (usage$input_tokens %||% 0) +
      (usage$cache_creation_input_tokens %||% 0),
    output = usage$output_tokens %||% 0,
    cached_input = usage$cache_read_input_tokens %||% 0
  )
}

# https://docs.anthropic.com/en/api/handling-stop-reasons
method(value_finish_reason, ProviderAnthropic) <- function(provider, result) {
  reason <- result$stop_reason
  if (is.null(reason)) {
    return(NA_character_)
  }
  switch(
    reason,
    end_turn = "success",
    tool_use = "tool_use",
    max_tokens = "max_tokens",
    model_context_window_exceeded = "context_window",
    stop_sequence = "stop_sequence",
    refusal = "content_filter",
    I(reason)
  )
}

method(value_turn, ProviderAnthropic) <- function(
  provider,
  model,
  result,
  has_type = FALSE
) {
  value_turn_with_turns(
    provider,
    model,
    result,
    has_type = has_type
  )
}
method(value_turn_with_turns, ProviderAnthropic) <- function(
  provider,
  model,
  result,
  has_type = FALSE,
  turns = list()
) {
  document_sources <- anthropic_document_sources(
    provider,
    turns,
    result$content
  )
  contents <- list_c(lapply(result$content, function(content) {
    if (content$type == "text") {
      if (has_type && has_claude_structured_output(model@name)) {
        list(ContentJson(string = content$text))
      } else {
        c(
          list(ContentText(content$text)),
          anthropic_citations(content, document_sources)
        )
      }
    } else if (content$type == "tool_use") {
      if (has_type) {
        list(ContentJson(data = content$input$data))
      } else {
        if (is_string(content$input)) {
          content$input <- jsonlite::parse_json(content$input)
        }
        list(ContentToolRequest(content$id, content$name, content$input))
      }
    } else if (content$type == "server_tool_use") {
      request <- anthropic_server_tool_request(content)
      if (is.null(request)) list() else list(request)
    } else if (content$type == "web_search_tool_result") {
      list(anthropic_search_result(content))
    } else if (content$type == "web_fetch_tool_result") {
      list(anthropic_fetch_result(content))
    } else if (content$type == "thinking") {
      list(ContentThinking(
        content$thinking,
        extra = list(signature = content$signature)
      ))
    } else if (content$type == "redacted_thinking") {
      # https://platform.claude.com/docs/en/build-with-claude/thinking#redacted-thinking-blocks
      list(ContentThinking("", extra = list(redacted_data = content$data)))
    } else if (content$type == "fallback") {
      # https://platform.claude.com/docs/en/build-with-claude/refusals-and-fallback
      NULL
    } else {
      cli::cli_abort(
        "Unknown content type {.str {content$type}}.",
        .internal = TRUE
      )
    }
  }))
  contents <- contents %||% list()

  tokens <- value_tokens(provider, result)
  cache_write <- result$usage$cache_creation_input_tokens %||% 0
  # Anthropic charges 1.25x the input rate for cache writes; tokens$input
  # already counts them at 1.0x, so add the 0.25x surcharge for pricing.
  cost_tokens <- tokens
  cost_tokens$input <- cost_tokens$input + cache_write * 0.25
  cost <- get_token_cost(
    provider@name,
    serving_model(result) %||% model@name,
    cost_tokens
  )
  AssistantTurn(
    contents,
    json = result,
    tokens = unlist(tokens),
    cost = cost,
    finish_reason = value_finish_reason(provider, result)
  )
}

anthropic_citations <- function(block, document_sources = list()) {
  lapply(block$citations %||% list(), function(citation) {
    ContentCitation(
      source = anthropic_citation_source(citation, document_sources),
      grounded_span = block$text,
      cited_quote = citation$cited_text,
      extra = citation
    )
  })
}

anthropic_citation_source <- function(citation, document_sources) {
  url <- citation$url
  if (!is.null(url) && nzchar(url)) {
    return(WebSource(url = url, title = citation$title))
  }

  document_index <- citation$document_index
  is_valid_index <- is.numeric(document_index) &&
    length(document_index) == 1 &&
    !is.na(document_index) &&
    document_index >= 0 &&
    document_index == as.integer(document_index) &&
    document_index < length(document_sources)
  if (!is_valid_index) {
    return(NULL)
  }

  source <- document_sources[[document_index + 1L]]
  if (is.null(source)) {
    return(NULL)
  }

  WebSource(
    url = source@url,
    title = citation$document_title %||% source@title
  )
}

anthropic_server_tool_request <- function(block) {
  input <- block$input
  if (is_string(input)) {
    input <- jsonlite::parse_json(input)
  }
  if (is.null(input)) {
    return(NULL)
  }

  block$input <- input
  if (identical(block$name, "web_search")) {
    ContentToolRequestSearch(query = input$query %||% "", extra = block)
  } else if (identical(block$name, "web_fetch")) {
    ContentToolRequestFetch(url = input$url %||% "", extra = block)
  }
}

anthropic_search_result <- function(block) {
  results <- block$content
  is_result_list <- is.list(results) &&
    (length(results) == 0 || is.null(names(results)))
  sources <- if (is_result_list) {
    lapply(results, function(result) {
      WebSource(url = result$url, title = result$title)
    })
  } else {
    list()
  }

  ContentToolResponseSearch(
    sources = sources,
    extra = block
  )
}

anthropic_document_sources <- function(provider, turns, contents = list()) {
  sources <- list()

  for (turn in turns) {
    message <- as_json(provider, turn)
    if (is.null(message)) {
      next
    }
    for (block in message$content) {
      sources <- c(sources, anthropic_document_source(block))
    }
  }

  for (block in contents) {
    sources <- c(sources, anthropic_document_source(block))
  }

  sources
}

anthropic_document_source <- function(block) {
  if (identical(block$type, "document")) {
    return(list(anthropic_web_source(block$source$url)))
  }

  if (!identical(block$type, "web_fetch_tool_result")) {
    return(list())
  }

  result <- block$content
  if (!identical(result$type, "web_fetch_result")) {
    return(list())
  }

  list(anthropic_web_source(result$url))
}

anthropic_web_source <- function(url) {
  if (!is_string(url) || !nzchar(url)) {
    return(NULL)
  }
  WebSource(url = url)
}

anthropic_fetch_result <- function(block) {
  result <- block$content
  success <- identical(result$type, "web_fetch_result")
  ContentToolResponseFetch(
    url = if (success) result$url else NULL,
    status = if (success) "success" else "error",
    extra = block
  )
}

# Token counting ----------------------------------------------------------

# https://docs.anthropic.com/en/docs/build-with-claude/token-counting
method(count_tokens, ProviderAnthropic) <- function(
  provider,
  model,
  ...,
  system_prompt = NULL,
  tools = list(),
  type = NULL
) {
  turn <- user_turn(...)

  req <- base_request(provider)
  req <- req_url_path_append(req, "messages/count_tokens")

  if (!is.null(system_prompt)) {
    system <- list(list(
      type = "text",
      text = system_prompt,
      cache_control = cache_control(provider)
    ))
  } else {
    system <- NULL
  }

  if (!is.null(type)) {
    if (
      has_claude_structured_output(model@name) &&
        !type_has_additional_properties(type)
    ) {
      output_config <- list(
        format = list(
          type = "json_schema",
          schema = as_json(provider, type)
        )
      )
      tool_choice <- NULL
    } else {
      tool_def <- structured_output_tool(provider, type)
      tools[[tool_def@name]] <- tool_def
      tool_choice <- list(type = "tool", name = tool_def@name)
      output_config <- NULL
    }
  } else {
    tool_choice <- NULL
    output_config <- NULL
  }
  tools <- chat_body_tools(provider, tools)

  body <- compact(list(
    model = model@name,
    system = system,
    messages = list(as_json(provider, turn, is_last = TRUE)),
    tools = tools,
    tool_choice = tool_choice,
    output_config = output_config
  ))

  req <- req_body_json(req, body)
  req <- req_headers(req, !!!provider@extra_headers)

  resp <- req_perform(req)
  resp_body_json(resp)$input_tokens
}

# The model that produced the returned message. `result$model` is unreliable
# for a mid-output fallback in a stream (it keeps the requested model named at
# `message_start`), so prefer the last `fallback` block's `to.model`.
serving_model <- function(result) {
  to_models <- compact(lapply(result$content, function(content) {
    if (identical(content$type, "fallback")) content$to$model
  }))
  if (length(to_models) > 0) {
    to_models[[length(to_models)]]
  } else {
    result$model
  }
}

# ellmer -> Claude --------------------------------------------------------------

method(as_json, list(ProviderAnthropic, Turn)) <- function(
  provider,
  x,
  ...,
  is_last = FALSE
) {
  if (is_system_turn(x)) {
    # claude passes system prompt as separate arg
    NULL
  } else if (is_user_turn(x) || is_assistant_turn(x)) {
    x <- turn_contents_expand(x)
    content <- as_json(provider, x@contents, ...)
    if (length(content) == 0) {
      if (!is_assistant_turn(x)) {
        return()
      }
      # Dropping empty assistant turns confuses the model, so send a
      # placeholder instead (#711, #1070)
      content <- list(list(type = "text", text = "[empty string]"))
    }

    # Add caching to the last content block in the last turn
    # https://docs.claude.com/en/docs/build-with-claude/prompt-caching#how-automatic-prefix-checking-works
    if (is_last) {
      content[[length(content)]]$cache_control <- cache_control(provider)
    }
    list(role = x@role, content = content)
  } else {
    cli::cli_abort("Unknown role {x@role}", .internal = TRUE)
  }
}

method(as_json, list(ProviderAnthropic, ContentText)) <- function(
  provider,
  x,
  ...
) {
  if (is_whitespace(x@text)) {
    list(type = "text", text = "[empty string]")
  } else {
    list(type = "text", text = x@text)
  }
}

method(as_json, list(ProviderAnthropic, ContentPDF)) <- function(
  provider,
  x,
  ...
) {
  if (!is.null(x@url)) {
    source <- list(type = "url", url = x@url)
  } else {
    source <- list(type = "base64", media_type = x@type, data = x@data)
  }
  list(type = "document", source = source)
}

method(as_json, list(ProviderAnthropic, ContentDocument)) <- function(
  provider,
  x,
  ...
) {
  # Anthropic's document block has a single text source type whose media_type
  # must literally be "text/plain", so any text-based document is coerced to
  # that; the title is then the only hint about what the model is looking at
  if (!is_text_document(x@mime_type)) {
    cli::cli_abort(c(
      "Anthropic doesn't support {.str {x@mime_type}} documents.",
      i = "Convert the document to plain text or PDF first."
    ))
  }

  text <- rawToChar(jsonlite::base64_dec(x@data))
  if (!all(validUTF8(text))) {
    cli::cli_abort(c(
      "Anthropic requires document content to be valid UTF-8 text.",
      i = "Convert the document to plain text or PDF first."
    ))
  }
  Encoding(text) <- "UTF-8"

  list(
    type = "document",
    title = x@filename,
    source = list(
      type = "text",
      media_type = "text/plain",
      data = text
    )
  )
}

method(as_json, list(ProviderAnthropic, ContentUploaded)) <- function(
  provider,
  x,
  ...
) {
  # https://platform.claude.com/docs/en/build-with-claude/files#file-types-and-content-blocks
  block_type <- if (grepl("^image/", x@mime_type)) {
    "image"
  } else {
    switch(
      x@mime_type,
      "text/csv" = "container_upload",
      "application/json" = "container_upload",
      "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" = "container_upload",
      "application/vnd.ms-excel" = "container_upload",
      "text/xml" = "container_upload",
      "application/xml" = "container_upload",
      "document"
    )
  }

  # Unlike document/image blocks, container_upload (for the code execution
  # tool) takes file_id directly rather than a source object.
  if (block_type == "container_upload") {
    list(type = block_type, file_id = x@uri)
  } else {
    list(type = block_type, source = list(type = "file", file_id = x@uri))
  }
}

method(as_json, list(ProviderAnthropic, ContentImageRemote)) <- function(
  provider,
  x,
  ...
) {
  list(
    type = "image",
    source = list(
      type = "url",
      url = x@url
    )
  )
}

method(as_json, list(ProviderAnthropic, ContentImageInline)) <- function(
  provider,
  x,
  ...
) {
  list(
    type = "image",
    source = list(
      type = "base64",
      media_type = x@type,
      data = x@data
    )
  )
}

# https://docs.anthropic.com/en/docs/build-with-claude/tool-use#handling-tool-use-and-tool-result-content-blocks
method(as_json, list(ProviderAnthropic, ContentToolRequest)) <- function(
  provider,
  x,
  ...
) {
  list(
    type = "tool_use",
    id = x@id,
    name = x@name,
    input = x@arguments
  )
}

# https://docs.anthropic.com/en/docs/build-with-claude/tool-use#handling-tool-use-and-tool-result-content-blocks
method(as_json, list(ProviderAnthropic, ContentToolResult)) <- function(
  provider,
  x,
  ...
) {
  list(
    type = "tool_result",
    tool_use_id = x@request@id,
    content = tool_string(x),
    is_error = tool_errored(x)
  )
}

method(as_json, list(ProviderAnthropic, ToolDef)) <- function(
  provider,
  x,
  ...
) {
  list(
    name = x@name,
    description = x@description,
    input_schema = compact(as_json(provider, x@arguments, ...))
  )
}

method(as_json, list(ProviderAnthropic, ContentThinking)) <- function(
  provider,
  x,
  ...
) {
  if (!is.null(x@extra$redacted_data)) {
    return(list(type = "redacted_thinking", data = x@extra$redacted_data))
  }

  if (identical(x@thinking, "")) {
    return()
  }

  if (is.null(x@extra$signature) || !nzchar(x@extra$signature)) {
    # Unsigned thinking blocks are rejected by the Anthropic API, so replay
    # thinking from other providers as plain text.
    return(as_json(provider, ContentText(format(x)), ...))
  }

  list(
    type = "thinking",
    thinking = x@thinking,
    signature = x@extra$signature
  )
}

anthropic_replay_annotation <- function(content) {
  replayable <- c(
    "server_tool_use",
    "web_search_tool_result",
    "web_fetch_tool_result"
  )
  if (
    !is.null(content@extra) &&
      !is.null(content@extra$type) &&
      content@extra$type %in% replayable
  ) {
    content@extra
  }
}

# Batch chat -------------------------------------------------------------------

method(has_batch_support, ProviderAnthropic) <- function(provider) {
  TRUE
}

# https://docs.anthropic.com/en/api/creating-message-batches
method(batch_submit, ProviderAnthropic) <- function(
  provider,
  model,
  conversations,
  type = NULL
) {
  req <- base_request(provider)
  req <- req_url_path_append(req, "/messages/batches")

  requests <- map(seq_along(conversations), function(i) {
    params <- chat_body(
      provider,
      model,
      stream = FALSE,
      turns = conversations[[i]],
      type = type
    )
    list(
      custom_id = paste0("chat-", i),
      params = params
    )
  })
  req <- req_body_json(req, list(requests = requests))

  resp <- req_perform(req)
  resp_body_json(resp)
}

# https://docs.anthropic.com/en/api/retrieving-message-batches
method(batch_poll, ProviderAnthropic) <- function(provider, batch) {
  req <- base_request(provider)
  req <- req_url_path_append(req, "/messages/batches", batch$id)
  resp <- req_perform(req)

  resp_body_json(resp)
}

method(batch_status, ProviderAnthropic) <- function(provider, batch) {
  counts <- batch$request_counts
  list(
    working = batch$processing_status != "ended",
    n_processing = batch$request_counts$processing,
    n_succeeded = batch$request_counts$succeeded,
    n_failed = counts$errored + counts$canceled + counts$expired
  )
}

# https://docs.anthropic.com/en/api/retrieving-message-batch-results
method(batch_retrieve, ProviderAnthropic) <- function(provider, batch) {
  req <- base_request(provider)
  req <- req_url(req, batch$results_url)
  req <- req_progress(req, "down")

  path <- withr::local_tempfile()
  req <- req_perform(req, path = path)

  lines <- readLines(path, warn = FALSE)
  json <- lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE)

  ids <- as.numeric(gsub("chat-", "", map_chr(json, "[[", "custom_id")))
  results <- lapply(json, "[[", "result")
  results[order(ids)]
}

method(batch_result_turn, ProviderAnthropic) <- function(
  provider,
  model,
  result,
  has_type = FALSE
) {
  if (!is.null(result) && identical(result$type, "succeeded")) {
    value_turn(provider, model, result$message, has_type = has_type)
  } else {
    detail <- result$error$error$message %||% result$error$message
    type <- result$type %||% "failed"
    msg <- if (!is.null(detail) && nzchar(detail)) {
      paste0("Batch request ", type, ": ", detail)
    } else {
      paste0("Batch request ", type, ".")
    }
    batch_result_error(msg, response = result)
  }
}

# Models -----------------------------------------------------------------------

#' @export
#' @rdname chat_anthropic
models_claude <- function(
  base_url = NULL,
  api_key = NULL,
  credentials = NULL
) {
  base_url <- base_url %||% anthropic_base_url()
  credentials <- as_credentials(
    "models_anthropic",
    function() anthropic_key(),
    credentials = credentials,
    api_key = api_key
  )

  provider <- ProviderAnthropic(
    name = "Anthropic",
    base_url = base_url,
    credentials = credentials,
    cache = "none"
  )

  models_list(provider)
}

#' @export
#' @rdname chat_anthropic
models_anthropic <- models_claude

method(models_list, ProviderAnthropic) <- function(provider) {
  req <- base_request(provider)
  req <- req_url_path_append(req, "/models")
  resp <- req_perform(req)

  json <- resp_body_json(resp)

  id <- map_chr(json$data, "[[", "id")
  display_name <- map_chr(json$data, "[[", "display_name")
  created_at <- as.POSIXct(map_chr(json$data, "[[", "created_at"))

  df <- data.frame(
    id = id,
    name = display_name,
    created_at = created_at,
    max_context_length = map_token_limit(json$data, "max_input_tokens")
  )
  df <- cbind(df, match_prices("Anthropic", df$id))
  df[order(-xtfrm(df$created_at)), ]
}

# Helpers ----------------------------------------------------------------

# From httr2
backoff_default <- function(i) {
  round(min(stats::runif(1, min = 1, max = 2^i), 60), 1)
}

cache_control <- function(provider) {
  if (provider@cache == "none") {
    NULL
  } else {
    list(
      type = "ephemeral",
      ttl = provider@cache
    )
  }
}

method(structured_output_tool, ProviderAnthropic) <- function(provider, type) {
  new_structured_output_tool("_structured_tool_call", type)
}

has_claude_structured_output <- function(model) {
  # Matches Claude 4.5+ models, including major versions 5 and later.
  # The name segment is restricted to [a-z] so that version-first names
  # (claude-3-5-sonnet-*, claude-4-sonnet-*) don't match. The pattern isn't
  # anchored to the start so that Bedrock ids (anthropic.claude-*,
  # us.anthropic.claude-*) match too.
  # https://platform.claude.com/docs/en/build-with-claude/structured-outputs
  grepl("claude-[a-z]+-(4-[5-9]|[5-9]|[1-9]\\d)(-|$)", model)
}
