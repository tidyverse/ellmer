# Getting started --------------------------------------------------------

test_that("can make simple request", {
  chat <- chat_deepseek("Be as terse as possible; no punctuation")
  resp <- chat$chat("What is 1 + 1?", echo = FALSE)
  expect_match(resp, "2")
  expect_equal(unname(chat$last_turn()@tokens[1:2] > 0), c(TRUE, TRUE))
})

test_that("can make simple streaming request", {
  chat <- chat_deepseek("Be as terse as possible; no punctuation")
  resp <- coro::collect(chat$stream("What is 1 + 1?"))
  expect_match(paste0(unlist(resp), collapse = ""), "2")
})

test_that("can list models", {
  test_models(models_deepseek, has_max_context_length = TRUE)
})

# Common provider interface -----------------------------------------------

test_that("defaults are reported", {
  expect_snapshot(. <- chat_deepseek())
})

test_that("DeepSeek warns about and omits unsupported penalties", {
  provider <- ProviderDeepSeek(name = "", base_url = "")
  model <- test_model(
    params = params(
      frequency_penalty = 0.5,
      presence_penalty = 0.2,
      reasoning_effort = "max"
    )
  )

  cnd <- expect_warning(
    body <- chat_body(provider, model),
    class = "ellmer_unsupported_params"
  )
  penalties <- c("frequency_penalty", "presence_penalty")
  expect_equal(cnd$unknown, penalties)
  expect_false(any(penalties %in% names(body)))
  expect_equal(body$reasoning_effort, "max")
})

test_that("supports tool calling", {
  chat_fun <- chat_deepseek

  test_tools_simple(chat_fun)
})

test_that("can extract data", {
  chat_fun <- chat_deepseek

  test_data_extraction(chat_fun)
})

test_that("can use images", {
  chat_fun <- chat_deepseek

  test_images_inline(chat_fun)
  test_images_remote(chat_fun)
})
