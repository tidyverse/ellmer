# Getting started --------------------------------------------------------

test_that("can make simple request", {
  chat <- chat_openai_compatible_test()
  resp <- chat$chat("What is 1 + 1?", echo = FALSE)
  expect_match(resp, "2")
  expect_equal(unname(chat$last_turn()@tokens[1:2] > 0), c(TRUE, TRUE))
})

test_that("can make simple streaming request", {
  chat <- chat_openai_compatible_test()
  resp <- coro::collect(chat$stream("What is 1 + 1?"))
  expect_match(paste0(unlist(resp), collapse = ""), "2")
})

test_that("can list models", {
  test_models(models_openai)
})


# Common provider interface -----------------------------------------------

test_that("supports tool calling", {
  vcr::local_cassette("openai-tool")
  chat_fun <- chat_openai_compatible_test

  test_tools_simple(chat_fun)
})

test_that("can extract data", {
  chat_fun <- chat_openai_compatible_test

  test_data_extraction(chat_fun)
})

test_that("can use images", {
  vcr::local_cassette("openai-image")
  # Needs mini to get shape correct
  chat_fun <- \(...) chat_openai_compatible_test(model = "gpt-5.4-mini", ...)

  test_images_inline(chat_fun)
  test_images_remote(chat_fun)
})

test_that("can use pdfs", {
  vcr::local_cassette("openai-pdf")
  chat_fun <- chat_openai_compatible_test

  test_pdf_local(chat_fun)
})

# Can't round-trip test against the real API: OpenAI's Chat Completions
# endpoint only accepts PDFs in file parts. The MIME type is passed through
# for the benefit of other OpenAI-compatible backends.
test_that("documents are serialized as file parts", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  doc <- ContentDocument("text/csv", "YQ==", "data.csv")
  expect_equal(
    as_json(stub, doc),
    list(
      type = "file",
      file = list(
        filename = "data.csv",
        file_data = "data:text/csv;base64,YQ=="
      )
    )
  )
})

test_that("can match prices for some common models", {
  provider <- chat_openai_compatible_test()$get_provider()

  expect_true(has_cost(provider@name, "gpt-4.1"))
  expect_true(has_cost(provider@name, "gpt-4.1-2025-04-14"))
})

# Custom tests -----------------------------------------------------------------

test_that("can retrieve log_probs (#115)", {
  # gpt-5.6-luna doesn't return logprobs, so pin an older model that does
  chat <- chat_openai_compatible_test(
    model = "gpt-5.4-nano",
    params = params(log_probs = TRUE)
  )
  pieces <- coro::collect(chat$stream("Hi"))

  logprobs <- chat$last_turn()@json$choices[[1]]$logprobs$content
  expect_equal(
    length(logprobs),
    length(pieces) - 2 # leading "" + trailing \n
  )
})

test_that("structured data work with and without wrapper", {
  chat <- chat_openai_compatible_test()
  out <- chat$chat_structured(
    "Extract the number: apple, green, eleven",
    type = type_number()
  )
  expect_equal(out, 11)

  out <- chat$chat_structured(
    "Extract the number: apple, green, eleven",
    type = type_object(number = type_number())
  )
  expect_equal(out, list(number = 11))
})

# Custom -----------------------------------------------------------------

test_that("value_turn() treats empty content string as null", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  result <- list(
    choices = list(list(
      finish_reason = "stop",
      message = list(
        role = "assistant",
        content = "",
        tool_calls = list(list(
          id = "call_1",
          `function` = list(name = "fn", arguments = "{}")
        ))
      )
    ))
  )

  turn <- value_turn(stub, test_model(), result)
  # Empty content string should not produce ContentText("")
  expect_false(
    any(map_lgl(turn@contents, function(c) S7_inherits(c, ContentText)))
  )
  # Tool request should still be preserved
  expect_equal(length(turn@contents), 1)
  expect_true(S7_inherits(turn@contents[[1]], ContentToolRequest))
})

test_that("empty ContentText is dropped during serialization", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  # Assistant turn with only an empty ContentText should be dropped entirely
  turn <- AssistantTurn(list(ContentText("")))
  expect_null(as_json(stub, turn))

  # Multiple empty ContentText values are all dropped

  turn <- AssistantTurn(list(ContentText(""), ContentText("")))
  expect_null(as_json(stub, turn))

  # Empty ContentText is stripped but other content is preserved
  turn <- AssistantTurn(list(
    ContentText(""),
    ContentText("Hello")
  ))
  result <- as_json(stub, turn)
  expect_equal(
    result,
    list(list(
      role = "assistant",
      content = list(list(type = "text", text = "Hello"))
    ))
  )
})

test_that("empty ContentText is stripped but tool requests are preserved", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  turn <- AssistantTurn(list(
    ContentText(""),
    ContentToolRequest(name = "fn", arguments = list(), id = "call_1")
  ))
  result <- as_json(stub, turn)
  expect_equal(result[[1]]$role, "assistant")
  expect_equal(length(result[[1]]$tool_calls), 1)
  expect_null(result[[1]]$content)
})

test_that("stream_content extracts reasoning_content and reasoning", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  event_content <- list(
    choices = list(list(delta = list(reasoning_content = "think")))
  )
  result <- stream_content(stub, event_content)
  expect_length(result, 1)
  expect_s3_class(result[[1]], "ellmer::ContentThinking")
  expect_equal(result[[1]]@thinking, "think")

  event_reasoning <- list(
    choices = list(list(delta = list(reasoning = "think")))
  )
  result <- stream_content(stub, event_reasoning)
  expect_length(result, 1)
  expect_s3_class(result[[1]], "ellmer::ContentThinking")
  expect_equal(result[[1]]@thinking, "think")

  event_text <- list(choices = list(list(delta = list(content = "hello"))))
  result <- stream_content(stub, event_text)
  expect_length(result, 1)
  expect_s3_class(result[[1]], "ellmer::ContentText")
  expect_equal(result[[1]]@text, "hello")
})

test_that("value_turn extracts reasoning_content and reasoning", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  result_content <- list(
    choices = list(list(
      finish_reason = "stop",
      message = list(
        role = "assistant",
        reasoning_content = "Let me think...",
        content = "The answer is 42."
      )
    ))
  )
  turn <- value_turn(stub, test_model(), result_content)
  expect_equal(length(turn@contents), 2)
  expect_s3_class(turn@contents[[1]], "ellmer::ContentThinking")
  expect_equal(turn@contents[[1]]@thinking, "Let me think...")
  expect_s3_class(turn@contents[[2]], "ellmer::ContentText")
  expect_equal(turn@contents[[2]]@text, "The answer is 42.")

  result_reasoning <- list(
    choices = list(list(
      finish_reason = "stop",
      message = list(
        role = "assistant",
        reasoning = "Let me think...",
        content = "The answer is 42."
      )
    ))
  )
  turn <- value_turn(stub, test_model(), result_reasoning)
  expect_equal(length(turn@contents), 2)
  expect_s3_class(turn@contents[[1]], "ellmer::ContentThinking")
  expect_equal(turn@contents[[1]]@thinking, "Let me think...")
  expect_s3_class(turn@contents[[2]], "ellmer::ContentText")
  expect_equal(turn@contents[[2]]@text, "The answer is 42.")
})

test_that("refusals are kept as text and reported as filtered (#1265)", {
  body <- list(
    choices = list(list(
      finish_reason = "stop",
      message = list(role = "assistant", refusal = "I can't help with that.")
    ))
  )
  local_mocked_responses(\(req) response_json(body = body))
  chat <- chat_openai_compatible(
    "https://example.com",
    model = "gpt-4.1",
    credentials = \() "key"
  )

  expect_snapshot(. <- chat$chat("Hi", echo = "none"))
  expect_equal(chat$last_turn()@text, "I can't help with that.")
  expect_equal(chat$last_turn()@finish_reason, "content_filter")

  expect_snapshot(
    chat$chat_structured("Hi", type = type_string()),
    error = TRUE
  )
})

test_that("streamed refusals are kept as text (#1265)", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")
  events <- lapply(
    c(
      '{"choices": [{"index": 0, "delta": {"content": "", "refusal": null}}]}',
      '{"choices": [{"index": 0, "delta": {"refusal": "I can"}}]}',
      '{"choices": [{"index": 0, "delta": {"refusal": "not help."}}]}',
      '{"choices": [{"index": 0, "delta": {}, "finish_reason": "stop"}]}'
    ),
    jsonlite::parse_json
  )

  text <- lapply(events, \(event) stream_text(stub, event))
  expect_equal(text, list("", "I can", "not help.", NULL))

  result <- reduce(events, \(x, y) stream_merge_chunks(stub, x, y))
  turn <- value_turn(stub, test_model(), result)
  expect_equal(turn@text, "I cannot help.")
  expect_equal(turn@finish_reason, "content_filter")
})

test_that("a null or empty refusal is ignored (#1265)", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  for (refusal in list(NULL, "")) {
    message <- list(role = "assistant", content = "Hi", refusal = refusal)
    result <- list(
      choices = list(list(finish_reason = "stop", message = message))
    )
    turn <- value_turn(stub, test_model(), result)
    expect_equal(turn@contents, list(ContentText("Hi")))
    expect_equal(turn@finish_reason, "success")
  }
})

test_that("as_json drops reasoning_content by default", {
  stub <- ProviderOpenAICompatible(name = "", base_url = "")

  turn <- AssistantTurn(list(
    ContentThinking("Let me think..."),
    ContentText("The answer is 42.")
  ))
  result <- as_json(stub, turn)
  expect_null(result[[1]]$reasoning_content)
  expect_equal(
    result[[1]]$content,
    list(list(type = "text", text = "The answer is 42."))
  )
})

test_that("as_json preserves reasoning_content when preserve_thinking = TRUE", {
  stub <- ProviderOpenAICompatible(
    name = "",
    base_url = "",
    preserve_thinking = TRUE
  )

  turn <- AssistantTurn(list(
    ContentThinking("Let me think..."),
    ContentText("The answer is 42.")
  ))
  result <- as_json(stub, turn)
  expect_equal(result[[1]]$reasoning, "Let me think...")
  expect_equal(
    result[[1]]$content,
    list(list(type = "text", text = "The answer is 42."))
  )
})

test_that("as_json specialised for OpenAI", {
  withr::local_options(lifecycle_verbosity = "quiet")
  stub <- ProviderOpenAI(name = "", base_url = "", strict = TRUE)

  expect_snapshot(
    as_json(stub, type_object(.additional_properties = TRUE)),
    error = TRUE
  )

  obj <- type_object(x = type_number(required = FALSE))
  expect_equal(
    as_json(stub, obj),
    list(
      type = "object",
      description = "",
      properties = list(x = list(type = c("number", "null"), description = "")),
      required = list("x"),
      additionalProperties = FALSE
    )
  )

  obj <- type_object(
    x = type_enum(c("a", "b")),
    y = type_enum(c("a", "b"), required = FALSE)
  )
  json <- as_json(stub, obj)
  expect_equal(json$properties$x$enum, list("a", "b"))
  expect_equal(format(to_json(json$properties$y$enum)), '["a","b",null]')
})

test_that("as_json() references uploaded documents but rejects images", {
  provider <- ProviderOpenAICompatible("test", "model", "base_url")
  expect_equal(
    as_json(provider, ContentUploaded("file-1", "application/pdf")),
    list(type = "file", file = list(file_id = "file-1"))
  )
  expect_snapshot(
    error = TRUE,
    as_json(provider, ContentUploaded("file-1", "image/png"))
  )
})

test_that("structured output includes `strict` only when the provider is strict", {
  tool_def <- tool(
    function(x, y = 1) x + y,
    "Add numbers",
    arguments = list(
      x = type_number("First"),
      y = type_number("Second", required = FALSE)
    )
  )
  type <- type_object(x = type_number())

  non_strict <- ProviderOpenAICompatible(name = "", base_url = "")
  body <- chat_body(
    non_strict,
    test_model(),
    turns = list(),
    tools = list(tool_def),
    type = type
  )
  expect_null(body$response_format$json_schema$strict)
  fn <- body$tools[[1]]$`function`
  expect_null(fn$strict)
  expect_equal(unlist(fn$parameters$required), "x")

  strict <- ProviderOpenAICompatible(name = "", base_url = "", strict = TRUE)
  body <- chat_body(
    strict,
    test_model(),
    turns = list(),
    tools = list(tool_def),
    type = type
  )
  expect_true(body$response_format$json_schema$strict)
  fn <- body$tools[[1]]$`function`
  expect_true(fn$strict)
  expect_equal(unlist(fn$parameters$required), c("x", "y"))
  expect_equal(fn$parameters$properties$y$type, c("number", "null"))
})

test_that("image detail is sent", {
  provider <- ProviderOpenAICompatible(name = "", base_url = "")
  image <- content_image_url("data:image/png;base64,abcd", detail = "low")
  expect_equal(as_json(provider, image)$image_url$detail, "low")
})
