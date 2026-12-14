test_that("can get chats/data from completed request", {
  chat <- chat_openai_test()

  prompts <- list(
    "What's the capital of Iowa?",
    "What's the capital of New York?",
    "What's the capital of California?",
    "What's the capital of Texas?"
  )
  chats <- batch_chat(
    chat,
    prompts,
    path = test_path("batch/state-capitals.json")
  )
  expect_length(chats, 4)

  out <- batch_chat_text(
    chat,
    prompts,
    path = test_path("batch/state-capitals.json")
  )
  expect_equal(
    gsub("\\.$", "", out),
    c("Des Moines", "Albany", "Sacramento", "Austin")
  )

  type_state <- type_object(name = type_string("State name"))
  data <- batch_chat_structured(
    chat,
    prompts,
    path = test_path("batch/state-name.json"),
    type = type_state
  )
  expect_equal(nrow(data), 4)
})

test_that("tokens only logged on first retrieval", {
  local_tokens()

  prompts <- list(
    "What's the capital of Iowa?",
    "What's the capital of New York?",
    "What's the capital of California?",
    "What's the capital of Texas?"
  )
  suppressWarnings(batch_chat(
    chat_openai_test(),
    prompts,
    path = test_path("batch/state-capitals.json"),
    ignore_hash = TRUE
  ))
  expect_equal(nrow(the$tokens), 0)
})

test_that("errors if chat/provider/prompts don't match previous run", {
  chat <- chat_anthropic_test(system_prompt = "Be cool")
  prompts <- list("What's the capital of Iowa?")
  path <- test_path("batch/state-capitals.json")
  expect_snapshot(batch_chat(chat, prompts, path), error = TRUE)

  expect_snapshot(
    batch_chat_structured(chat, prompts, path, type = type_string()),
    error = TRUE
  )
})

test_that("can override hash check", {
  chat <- chat_openai_test(system_prompt = "Be cool")
  prompts <- list("a", "b", "c", "d")
  path <- test_path("batch/state-capitals.json")
  expect_snapshot(. <- batch_chat(chat, prompts, path, ignore_hash = TRUE))
})

test_that("steps through in logical order, writing to disk at end step", {
  chat <- chat_openai_test()
  prompts <- list("What's your name")
  local_mocked_bindings(
    batch_submit = function(...) list(id = "123"),
    batch_poll = function(...) list(id = "123", results = TRUE),
    batch_status = function(...) list(working = FALSE),
    batch_retrieve = function(...) list(x = 1),
    batch_result_turn = function(...) list()
  )

  path <- withr::local_tempfile()
  read_stage <- function() jsonlite::read_json(path)$stage

  job <- BatchJob$new(chat, prompts, path)
  completed <- \() batch_chat_completed(chat, prompts, path)

  expect_equal(job$stage, "submitting")
  expect_false(completed())

  job$step()
  expect_equal(job$stage, "waiting")
  expect_equal(read_stage(), "waiting")
  expect_equal(job$batch, list(id = "123"))
  expect_true(completed())

  job$step()
  expect_equal(job$stage, "retrieving")
  expect_equal(read_stage(), "retrieving")
  expect_equal(job$batch, list(id = "123", results = TRUE))
  expect_true(completed())

  job$step()
  expect_equal(job$stage, "done")
  expect_equal(read_stage(), "done")
  expect_equal(job$results, list(x = 1))
  expect_true(completed())
})

test_that("can run all steps at once", {
  local_mocked_bindings(
    batch_submit = function(...) list(id = "123"),
    batch_poll = function(...) list(id = "123", results = TRUE),
    batch_status = function(...) list(working = FALSE),
    batch_retrieve = function(...) list(x = 1),
    batch_result_turn = function(...) list()
  )

  path <- withr::local_tempfile()
  job <- BatchJob$new(
    chat = chat_openai_test(),
    prompts = list("What's your name"),
    path = path
  )
  job$step_until_done()
  expect_equal(job$stage, "done")
  expect_equal(job$results, list(x = 1))
})

test_that("step_until_done returns NULL when wait = FALSE and not complete", {
  local_mocked_bindings(
    batch_submit = function(...) list(id = "123"),
    batch_poll = function(...) list(id = "123", results = TRUE),
    batch_status = function(...) list(working = TRUE)
  )

  path <- withr::local_tempfile()
  job <- BatchJob$new(
    chat = chat_openai_test(),
    prompts = list("What's your name"),
    path = path,
    wait = FALSE
  )
  expect_null(job$step_until_done())
})

test_that("batch_chat_* return NULL when wait = FALSE and not complete", {
  local_mocked_bindings(
    batch_submit = function(...) list(id = "123"),
    batch_poll = function(...) list(id = "123", results = TRUE),
    batch_status = function(...) list(working = TRUE)
  )

  path <- withr::local_tempfile()
  result_chat <- batch_chat(
    chat_openai_test(),
    list("What's your name"),
    path = path,
    wait = FALSE
  )
  expect_null(result_chat)

  result_text <- batch_chat_text(
    chat_openai_test(),
    list("What's your name"),
    path = path,
    wait = FALSE
  )
  expect_null(result_text)

  result_structured <- batch_chat_structured(
    chat_openai_test(),
    list("What's your name"),
    path = path,
    type = type_string(),
    wait = FALSE
  )
  expect_null(result_structured)
})

test_that("informative error for bad inputs", {
  chat_openai <- chat_openai_test()
  chat_ollama <- chat_openai_test()
  chat_ollama$.__enclos_env__$private$provider <- ProviderOllama(
    name = "ollama",
    base_url = "base_url"
  )

  expect_snapshot(error = TRUE, {
    batch_chat(1)
    batch_chat(chat_ollama)
    batch_chat(chat_openai, "a")
    batch_chat(chat_openai, list("a"), path = 1)
    batch_chat(chat_openai, list("a"), path = "x", wait = 1)
  })
})

test_that("batch_chat_structured records failed batch items in .error", {
  ok_body <- list(
    output = list(list(
      type = "message",
      content = list(list(type = "output_text", text = '{"x":"hello"}'))
    )),
    usage = list(input_tokens = 10L, output_tokens = 2L)
  )
  rate_limited <- list(
    status_code = 429L,
    body = list(error = list(message = "Rate limit reached"))
  )

  local_mocked_bindings(
    batch_submit = function(...) list(id = "123"),
    batch_poll = function(...) list(id = "123"),
    batch_status = function(...) {
      list(working = FALSE, n_processing = 0L, n_succeeded = 1L, n_failed = 1L)
    },
    batch_retrieve = function(...) {
      list(list(status_code = 200L, body = ok_body), rate_limited)
    }
  )

  path <- withr::local_tempfile(fileext = ".json")
  out <- batch_chat_structured(
    chat_openai_test(),
    list("first", "second"),
    path = path,
    type = type_object(x = type_string())
  )

  expect_equal(out$x, c("hello", NA_character_))
  expect_null(out$.error[[1]])
  expect_s3_class(out$.error[[2]], "ellmer_batch_error")
  expect_equal(out$.error[[2]]$status_code, 429L)
  expect_match(conditionMessage(out$.error[[2]]), "429")
  expect_match(conditionMessage(out$.error[[2]]), "Rate limit reached")

  # batch_chat() and batch_chat_text() continue to return NULL / NA for failed items
  chats <- batch_chat(chat_openai_test(), list("first", "second"), path = path)
  expect_null(chats[[2]])
  texts <- batch_chat_text(
    chat_openai_test(),
    list("first", "second"),
    path = path
  )
  expect_true(is.na(texts[[2]]))
})

test_that("batch_result_turn returns ellmer_batch_error for failed items across providers", {
  claude <- chat_anthropic(credentials = function() "key")
  claude_err <- batch_result_turn(
    claude$get_provider(),
    claude$get_model_object(),
    list(type = "errored", error = list(error = list(message = "Overloaded")))
  )
  expect_s3_class(claude_err, "ellmer_batch_error")
  expect_match(conditionMessage(claude_err), "Overloaded")

  groq <- chat_groq(credentials = function() "key")
  groq_err <- batch_result_turn(
    groq$get_provider(),
    groq$get_model_object(),
    list(
      status_code = 429L,
      body = list(error = list(message = "Too many requests"))
    )
  )
  expect_s3_class(groq_err, "ellmer_batch_error")
  expect_equal(groq_err$status_code, 429L)

  gemini <- chat_google_gemini(credentials = function() "key")
  gemini_err <- batch_result_turn(
    gemini$get_provider(),
    gemini$get_model_object(),
    list(status_code = 503L, error = list(message = "Service unavailable"))
  )
  expect_s3_class(gemini_err, "ellmer_batch_error")
  expect_equal(gemini_err$status_code, 503L)
})
