# defaults are reported

    Code
      . <- chat_openai()
    Message
      Using model = "gpt-6.1-terra".

# file_upload() validates expires_in_h

    Code
      file_upload(provider, path, expires_in_h = 0.5)
    Condition
      Error in `method(file_upload, ellmer::ProviderOpenAI)`:
      ! `expires_in_h` must be a number between 1 and 720, not the number 0.5.
    Code
      file_upload(provider, path, expires_in_h = 31 * 24)
    Condition
      Error in `method(file_upload, ellmer::ProviderOpenAI)`:
      ! `expires_in_h` must be a number between 1 and 720, not the number 744.

# batch_status() errors if the batch failed validation

    Code
      batch_status(provider, list(status = "failed", errors = errors))
    Condition
      Error in `method(batch_status, ellmer::ProviderOpenAI)`:
      ! Batch failed validation.
      x Invalid {model}.
    Code
      batch_status(provider, list(status = "failed", errors = NULL))
    Condition
      Error in `method(batch_status, ellmer::ProviderOpenAI)`:
      ! Batch failed validation.
      x The provider didn't return any error details.

