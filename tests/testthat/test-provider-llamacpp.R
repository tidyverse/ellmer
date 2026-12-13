# Getting started --------------------------------------------------------

test_that("can make simple request", {
  chat <- chat_llamacpp_test("Be as terse as possible; no punctuation")
  resp <- chat$chat("What is 1 + 1?", echo = FALSE)
  expect_match(resp, "2")
  expect_equal(unname(chat$last_turn()@tokens[1:2] > 0), c(TRUE, TRUE))
})

test_that("can make simple streaming request", {
  chat <- chat_llamacpp_test("Be as terse as possible; no punctuation")
  resp <- coro::collect(chat$stream("What is 1 + 1?"))
  expect_match(paste0(unlist(resp), collapse = ""), "2")
})

test_that("can list models", {
  skip_if_no_llamacpp()
  test_models(models_llamacpp, has_max_context_length = TRUE)
})

test_that("model listing reads the max context length", {
  local_mocked_responses(function(req) {
    response_json(
      body = list(
        data = list(
          list(id = "gemma3-1b", meta = list(n_ctx = 32768)),
          list(id = "old-server")
        )
      )
    )
  })

  models <- models_llamacpp(credentials = \() "")
  expect_equal(models$id, c("gemma3-1b", "old-server"))
  expect_equal(models$max_context_length, c(32768L, NA))
})

test_that("uses the loaded model if `model` is missing", {
  local_mocked_bindings(
    has_llamacpp = function(...) TRUE,
    models_llamacpp = function(...) list(id = "gemma3-1b")
  )

  expect_equal(chat_llamacpp()$get_model(), "gemma3-1b")
})

test_that("checks that requested model is loaded", {
  local_mocked_bindings(
    has_llamacpp = function(...) TRUE,
    models_llamacpp = function(...) list(id = "gemma3-1b")
  )

  expect_snapshot(chat_llamacpp(model = "not-a-real-model"), error = TRUE)
})
