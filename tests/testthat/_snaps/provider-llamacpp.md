# checks that requested model is loaded

    Code
      chat_llamacpp(model = "not-a-real-model")
    Condition
      Error in `chat_llamacpp()`:
      ! Model "not-a-real-model" is not available in llama.cpp.
      i See available models with `ellmer::models_llamacpp()`.

