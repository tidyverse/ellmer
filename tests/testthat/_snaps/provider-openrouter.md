# handles errors

    Code
      chat$chat("What is 1 + 1?", echo = FALSE)
    Condition
      Error in `req_perform()`:
      ! HTTP 400 Bad Request.
      i temperature: Invalid input: expected number, received string
    Code
      chat$chat("What is 1 + 1?", echo = TRUE)
    Condition
      Error in `req_perform_connection()`:
      ! HTTP 400 Bad Request.
      i temperature: Invalid input: expected number, received string

# exchanges the code for a key

    Code
      str(request_summary(req))
    Output
      List of 3
       $ url    : chr "https://openrouter.ai/api/v1/auth/keys"
       $ headers: list()
       $ body   : List of 3
        ..$ code                 : chr "code"
        ..$ code_verifier        : chr "verifier"
        ..$ code_challenge_method: chr "S256"

# OpenRouter API key is detected, and missing credentials error

    Code
      default_openrouter_credentials()
    Condition
      Error:
      ! No OpenRouter credentials are available.
      i Set `OPENROUTER_API_KEY`, or call `chat_openrouter()` in an interactive session to log in.

# a revoked cached key is cleared and the user logs in again

    Code
      default_openrouter_credentials()()
    Condition
      Error:
      ! Your saved OpenRouter login is no longer valid.
      i Call `chat_openrouter()` in an interactive session to log in again.

# value_turn() preserves error checking

    Code
      value_turn(provider, model, result)
    Condition
      Error in `method(value_turn, ellmer::ProviderOpenRouter)`:
      ! Provider returned error
      i {
          "message": "boom"
      }

# model listing fails normally on request errors

    Code
      models_openrouter()
    Condition
      Error in `req_perform()`:
      ! Failed to connect to OpenRouter

