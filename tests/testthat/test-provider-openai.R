# Getting started --------------------------------------------------------

test_that("can make simple request", {
  chat <- chat_openai_test()
  resp <- chat$chat("What is 1 + 1?", echo = FALSE)
  expect_match(resp, "2")
  expect_equal(unname(chat$last_turn()@tokens[1:2] > 0), c(TRUE, TRUE))

  resp <- chat$chat("Double that", echo = FALSE)
  expect_match(resp, "4")
})

test_that("can make simple streaming request", {
  chat <- chat_openai_test()
  resp <- coro::collect(chat$stream("What is 1 + 1?"))
  expect_match(paste0(unlist(resp), collapse = ""), "2")
})

test_that("can list models", {
  test_models(models_openai)
})

# Common provider interface -----------------------------------------------

test_that("defaults are reported", {
  expect_snapshot(. <- chat_openai())
})

# No longer supports stop parameter
# test_that("supports standard parameters", {
#   chat_fun <- chat_openai_test

#   test_params_stop(chat_fun)
# })

test_that("supports tool calling", {
  vcr::local_cassette("openai-v2-tool")
  chat_fun <- chat_openai_test

  test_tools_simple(chat_fun)
})

test_that("custom tools receive and replay the model's text verbatim", {
  code <- 'path <- "a\\\\b"\ncat(path, "λ")\n'
  call <- list(
    type = "custom_tool_call",
    id = "ctc_item",
    call_id = "call_1",
    name = "run_r",
    input = code
  )
  answer <- list(
    type = "message",
    content = list(list(type = "output_text", text = "Done"))
  )
  requests <- list()
  local_mocked_responses(function(req) {
    requests <<- append(requests, list(req_get_body(req)))
    item <- if (length(requests) == 1) call else answer
    response_json(body = list(status = "completed", output = list(item)))
  })

  chat <- chat_openai(credentials = \() "key", echo = "none")
  received <- NULL
  run_r <- function(code) {
    received <<- code
    ContentToolResult(
      value = list(
        ContentText("a\\b λ"),
        ContentImageInline("image/png", "YWJj")
      ),
      extra = list(origin = "console")
    )
  }
  chat$register_tool(openai_tool_custom(run_r, "Run R code."))
  expect_equal(as.character(chat$chat("Run this")), "Done")
  expect_identical(received, code)
  expect_equal(
    requests[[1]]$tools[[1]],
    list(type = "custom", name = "run_r", description = "Run R code.")
  )
  turn <- chat$get_turns()[[2]]
  expect_equal(turn@finish_reason, "tool_use")
  expect_match(format(turn), code, fixed = TRUE)
  expect_equal(chat$get_turns()[[3]]@contents[[1]]@extra$origin, "console")

  chat$set_tools(list())
  chat$chat("Next")
  input <- requests[[3]]$input
  expect_length(input, 5)
  expect_equal(input[[2]], call[names(call) != "id"])
  expect_equal(
    input[[3]],
    list(
      type = "custom_tool_call_output",
      call_id = "call_1",
      output = list(
        list(type = "input_text", text = "a\\b λ"),
        list(type = "input_image", image_url = "data:image/png;base64,YWJj")
      )
    )
  )
})

test_that("custom tools send Lark and regex grammars to OpenAI", {
  tools <- NULL
  local_mocked_responses(function(req) {
    tools <<- req_get_body(req)$tools
    message <- list(
      type = "message",
      content = list(list(type = "output_text", text = "OK"))
    )
    response_json(body = list(status = "completed", output = list(message)))
  })

  chat <- chat_openai(credentials = \() "key", echo = "none")
  lark <- 'start: "yes" | "no"'
  regex <- "^item-\\d+$"
  chat$register_tools(list(
    openai_tool_custom(identity, "Vote.", name = "vote", grammar = lark),
    openai_tool_custom(
      identity,
      "Pick an item.",
      grammar = regex,
      syntax = "regex"
    )
  ))
  chat$chat("What can you do?")
  expect_equal(
    tools[[1]]$format,
    list(type = "grammar", syntax = "lark", definition = lark)
  )
  expect_equal(
    tools[[2]]$format,
    list(type = "grammar", syntax = "regex", definition = regex)
  )
})

test_that("custom tools require a Responses API provider", {
  custom <- openai_tool_custom(identity, "Echo text.")
  chat <- chat_openai_compatible("https://example.org", model = "test")
  expect_error(chat$register_tool(custom), "Responses API")
})

test_that("tools can return images", {
  vcr::local_cassette("openai-v2-tool-image")
  chat_fun <- chat_openai_test
  test_tool_image(chat_fun)
})

test_that("can extract data", {
  chat_fun <- chat_openai_test

  test_data_extraction(chat_fun)
})

test_that("can search web pages", {
  vcr::local_cassette("openai-v2-web-search")
  chat_fun <- \(...) chat_openai_test(model = "gpt-5.4-mini", ...)
  test_tool_web_search(
    chat_fun,
    openai_tool_web_search(),
    hint = "The CRAN archive page has this info."
  )
})

test_that("can use images", {
  vcr::local_cassette("openai-v2-image")
  # Needs mini to get shape correct
  chat_fun <- \(...) chat_openai_test(model = "gpt-5.4-mini", ...)

  test_images_inline(chat_fun)
  test_images_remote(chat_fun)
})

test_that("can use pdfs", {
  vcr::local_cassette("openai-v2-pdf")
  chat_fun <- chat_openai_test

  test_pdf_local(chat_fun)
})

test_that("file lifecycle works", {
  vcr::local_cassette("openai-files")
  test_file_lifecycle(chat_openai_test)
})

test_that("file_upload() validates expires_in_h", {
  provider <- chat_openai(credentials = \() "key")$get_provider()
  path <- test_path("apples.pdf")
  expect_snapshot(error = TRUE, {
    file_upload(provider, path, expires_in_h = 0.5)
    file_upload(provider, path, expires_in_h = 31 * 24)
  })
})

test_that("can use documents", {
  vcr::local_cassette("openai-v2-document")
  chat_fun <- chat_openai_test

  test_document_local(chat_fun)
})

test_that("documents and pdfs with a url are passed through as file_url", {
  provider <- chat_openai(credentials = \() "key")$get_provider()

  # filename must be omitted because the API rejects file_url + filename
  # together
  doc_url <- ContentDocument(
    "text/csv",
    "YQ==",
    "data.csv",
    url = "https://example.com/data.csv"
  )
  expect_equal(
    as_json(provider, doc_url),
    list(
      type = "message",
      role = "user",
      content = list(list(
        type = "input_file",
        file_url = "https://example.com/data.csv"
      ))
    )
  )

  pdf_url <- ContentPDF(
    "application/pdf",
    "YQ==",
    "x.pdf",
    url = "https://example.com/x.pdf"
  )
  expect_equal(
    as_json(provider, pdf_url),
    list(
      type = "message",
      role = "user",
      content = list(list(
        type = "input_file",
        file_url = "https://example.com/x.pdf"
      ))
    )
  )
})

test_that("as_json() marks message items with type = 'message' (#1153)", {
  provider <- chat_openai(credentials = \() "key")$get_provider()

  expect_equal(
    as_json(provider, ContentText("Hi"), role = "user")$type,
    "message"
  )
  expect_equal(
    as_json(provider, ContentText("Hi"), role = "assistant")$type,
    "message"
  )
  expect_equal(
    as_json(provider, ContentText("Hi"), role = "system")$type,
    "message"
  )
})

test_that("can match prices for some common models", {
  provider <- chat_openai(credentials = \() "key")$get_provider()

  expect_true(has_cost(provider@name, "gpt-4.1"))
  expect_true(has_cost(provider@name, "gpt-4.1-2025-04-14"))
})

# Custom tests -----------------------------------------------------------------

test_that("base_url defaults to OPENAI_BASE_URL when set", {
  withr::local_envvar(OPENAI_BASE_URL = "https://example.com/v1")
  chat <- chat_openai_test(credentials = \() "key")
  expect_equal(chat$get_provider()@base_url, "https://example.com/v1")

  local_mocked_bindings(models_list = \(provider) provider@base_url)
  expect_equal(models_openai(credentials = \() "key"), "https://example.com/v1")

  chat <- chat_openai_test(
    base_url = "https://explicit.com/v1",
    credentials = \() "key"
  )
  expect_equal(chat$get_provider()@base_url, "https://explicit.com/v1")

  withr::local_envvar(OPENAI_BASE_URL = "https://example.com/v1/")
  expect_equal(openai_base_url(), "https://example.com/v1")

  withr::local_envvar(OPENAI_BASE_URL = "")
  expect_equal(openai_base_url(), "https://api.openai.com/v1")

  withr::local_envvar(OPENAI_BASE_URL = NA)
  expect_equal(openai_base_url(), "https://api.openai.com/v1")
})

test_that("can retrieve log_probs (#115)", {
  chat <- chat_openai_test(params = params(log_probs = TRUE))
  chat$chat("Hi")
  expect_gt(length(chat$last_turn()@json$output[[1]]$content[[1]]$logprobs), 0)
})

test_that("structured data work with and without wrapper", {
  chat <- chat_openai_test()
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

test_that("service tier affects pricing", {
  vcr::local_cassette("openai-v2-service-tier")
  chat <- chat_openai_test(model = "gpt-5.4-mini", service_tier = "priority")
  chat$chat("Tell me a joke")

  last_turn <- chat$last_turn()
  tokens <- as.list(last_turn@tokens)
  priority_cost <- get_token_cost(
    chat$get_provider()@name,
    chat$get_model_object()@name,
    tokens,
    "priority"
  )
  expect_equal(last_turn@cost, priority_cost)

  # Confirm we have pricing for the priority tier
  default_cost <- get_token_cost(
    chat$get_provider()@name,
    chat$get_model_object()@name,
    tokens
  )
  expect_gt(last_turn@cost, default_cost)
})


test_that("batch retrieve succeeds even if JSON is mangled", {
  local_mocked_bindings(
    openai_download_file = function(provider, id, path) {
      writeLines('{"custom_id": "123", ', path)
    }
  )
  chat <- chat_openai_test()
  provider <- chat$get_provider()
  model <- chat$get_model_object()
  out <- batch_retrieve(provider, list(output_file_id = "123"))
  expect_equal(out, list(list(status_code = 500)))
  expect_equal(batch_result_turn(provider, model, out[[1]]), NULL)
})

test_that("can extract dummy response from malformed JSON", {
  expect_equal(
    openai_json_fallback('{"custom_id": "123", '),
    list(custom_id = "123", response = list(status_code = 500))
  )
})

test_that("value_turn handles NULL service_tier gracefully", {
  provider <- chat_openai(credentials = \() "key")$get_provider()

  result <- list(
    output = list(
      list(type = "message", content = list(list(text = "Hello")))
    ),
    usage = NULL,
    service_tier = NULL
  )

  expect_no_error(value_turn(provider, test_model(), result))
})

test_that("value_turn() doesn't parse truncated JSON (#1126)", {
  provider <- chat_openai(credentials = \() "key")$get_provider()

  result <- list(
    status = "incomplete",
    incomplete_details = list(reason = "max_output_tokens"),
    output = list(
      list(
        type = "message",
        content = list(list(type = "output_text", text = '{"x": '))
      )
    )
  )

  turn <- value_turn(provider, test_model(), result, has_type = TRUE)
  expect_equal(turn@contents[[1]]@string, '{"x": ')
  expect_equal(turn@finish_reason, "max_tokens")
})

test_that("value_turn() keeps OpenAI citation metadata without grounded_span", {
  provider <- chat_openai(credentials = \() "key")$get_provider()
  annotation <- list(
    type = "url_citation",
    start_index = 4L,
    end_index = 10L,
    url = "https://example.com",
    title = "Example"
  )
  result <- list(
    status = "completed",
    output = list(
      list(
        type = "message",
        content = list(
          list(
            type = "output_text",
            text = "The answer is grounded.",
            annotations = list(annotation)
          )
        )
      )
    ),
    usage = NULL
  )

  contents <- value_turn(provider, test_model(), result)@contents
  expect_s7_class(contents[[1]], ContentText)
  expect_s7_class(contents[[2]], ContentCitation)
  expect_equal(contents[[2]]@source@url, "https://example.com")
  expect_equal(contents[[2]]@source@title, "Example")
  expect_null(contents[[2]]@grounded_span)
  expect_equal(contents[[2]]@extra, annotation)
})

test_that("stream_content() emits OpenAI annotations and web activity", {
  provider <- chat_openai(credentials = \() "key")$get_provider()
  annotation <- list(
    type = "url_citation",
    start_index = 0L,
    end_index = 6L,
    url = "https://example.com",
    title = "Example"
  )
  citation <- stream_content(
    provider,
    list(
      type = "response.output_text.annotation.added",
      annotation = annotation
    ),
    completion = NULL
  )
  expect_length(citation, 1)
  expect_s7_class(citation[[1]], ContentCitation)
  expect_null(citation[[1]]@grounded_span)
  expect_equal(citation[[1]]@extra, annotation)

  activity <- stream_content(
    provider,
    list(
      type = "response.output_item.done",
      item = list(
        type = "web_search_call",
        action = list(type = "search", query = "ellmer citations")
      )
    ),
    completion = NULL
  )
  expect_length(activity, 1)
  expect_s7_class(activity[[1]], ContentToolRequestSearch)
  expect_equal(activity[[1]]@query, "ellmer citations")
})

test_that("stream_text() excludes OpenAI annotations", {
  provider <- chat_openai(credentials = \() "key")$get_provider()
  annotation <- list(
    type = "url_citation",
    url = "https://example.com",
    title = "Example"
  )

  expect_null(
    stream_text(
      provider,
      list(
        type = "response.output_text.annotation.added",
        annotation = annotation
      )
    )
  )
  expect_equal(
    stream_text(
      provider,
      list(type = "response.output_text.delta", delta = "answer")
    ),
    "answer"
  )
})

test_that("value_turn() handles web_search_call action types", {
  provider <- chat_openai(credentials = \() "key")$get_provider()

  make_result <- function(action) {
    list(
      id = "chatcmpl-1",
      object = "chat.completion",
      model = "gpt-4.1-mini",
      choices = list(list(
        index = 0L,
        message = list(
          role = "assistant",
          content = NULL
        ),
        finish_reason = "stop"
      )),
      output = list(
        list(
          id = "ws_1",
          type = "web_search_call",
          status = "completed",
          action = action
        )
      ),
      usage = list(
        prompt_tokens = 10,
        completion_tokens = 5,
        total_tokens = 15
      ),
      service_tier = "default"
    )
  }

  # search action with query
  turn <- value_turn(
    provider,
    test_model(),
    make_result(list(type = "search", query = "test query"))
  )
  expect_equal(turn@contents[[1]]@query, "test query")

  # open_page action with url
  turn <- value_turn(
    provider,
    test_model(),
    make_result(list(type = "open_page", url = "https://example.com"))
  )
  expect_s7_class(turn@contents[[1]], ContentToolRequestFetch)
  expect_equal(turn@contents[[1]]@url, "https://example.com")
  expect_identical(
    as_json(provider, turn@contents[[1]]),
    turn@contents[[1]]@extra
  )

  # find_in_page action with pattern
  turn <- value_turn(
    provider,
    test_model(),
    make_result(list(type = "find_in_page", pattern = "find this"))
  )
  expect_s7_class(turn@contents[[1]], ContentToolRequestSearch)
  expect_equal(turn@contents[[1]]@query, "find this")

  # search action without query
  turn <- value_turn(provider, test_model(), make_result(list(type = "search")))
  expect_equal(turn@contents[[1]]@query, "web search")

  # find_in_page action without pattern falls back
  turn <- value_turn(
    provider,
    test_model(),
    make_result(list(type = "find_in_page"))
  )
  expect_equal(turn@contents[[1]]@query, "web search")
})

# Token counting -----------------------------------------------------------

test_that("can count tokens", {
  vcr::local_cassette("openai-count-tokens")
  test_token_count(chat_openai_test)
})

test_that("tools and structured output include `strict` only when strict", {
  tool_def <- tool(
    function(x, y = 1) x + y,
    "Add numbers",
    arguments = list(
      x = type_number("First"),
      y = type_number("Second", required = FALSE)
    )
  )
  type <- type_object(x = type_number())

  non_strict <- ProviderOpenAI(name = "", base_url = "")
  body <- chat_body(
    non_strict,
    test_model(),
    turns = list(),
    tools = list(tool_def),
    type = type
  )
  expect_null(body$text$format$strict)
  expect_null(body$tools[[1]]$strict)
  expect_equal(unlist(body$tools[[1]]$parameters$required), "x")

  strict <- ProviderOpenAI(name = "", base_url = "", strict = TRUE)
  body <- chat_body(
    strict,
    test_model(),
    turns = list(),
    tools = list(tool_def),
    type = type
  )
  expect_true(body$text$format$strict)
  expect_true(body$tools[[1]]$strict)
  expect_equal(unlist(body$tools[[1]]$parameters$required), c("x", "y"))
})

test_that("as_json() serializes uploaded file references", {
  provider <- chat_openai(credentials = \() "key")$get_provider()
  expect_equal(
    as_json(provider, ContentUploaded("file-1", "application/pdf")),
    list(
      type = "message",
      role = "user",
      content = list(list(type = "input_file", file_id = "file-1"))
    )
  )
  expect_equal(
    as_json(provider, ContentUploaded("file-1", "image/png")),
    list(
      type = "message",
      role = "user",
      content = list(
        list(type = "input_image", file_id = "file-1", detail = "auto")
      )
    )
  )
})

test_that("image detail is sent", {
  provider <- ProviderOpenAI(name = "", base_url = "")
  image <- content_image_url("https://example.com/image.png", detail = "low")
  expect_equal(as_json(provider, image)$content[[1]]$detail, "low")
})

test_that("value_reasoning_tokens() reads reasoning tokens from usage", {
  provider <- chat_openai(credentials = \() "key")$get_provider()
  json <- list(
    usage = list(output_tokens_details = list(reasoning_tokens = 12))
  )
  expect_equal(value_reasoning_tokens(provider, json), 12)
  expect_null(value_reasoning_tokens(provider, list(usage = list())))
})
