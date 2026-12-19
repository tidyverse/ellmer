# defaults are reported

    Code
      . <- chat_deepseek()
    Message
      Using model = "deepseek-flash".

# warns about unsupported penalties

    Code
      . <- chat_params(provider, params)
    Condition
      Warning:
      Ignoring unsupported parameters: "frequency_penalty" and "presence_penalty"

