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

# refusals are kept as text and reported as filtered (#1265)

    Code
      . <- chat$chat("Hi", echo = "none")
    Condition
      Warning:
      Response was filtered by the provider's content moderation policy.

---

    Code
      chat$chat_structured("Hi", type = type_string())
    Condition
      Error:
      ! Response was filtered by the provider's content moderation policy.

