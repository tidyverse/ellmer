# Chat with a Google Gemini or Vertex AI model

![\[Official supported provider\]](figures/support-official.svg)

Google's AI offering is broken up into two parts: Gemini and Vertex AI.
Most enterprises are likely to use Vertex AI, and individuals are likely
to use Gemini.

`chat_google_gemini()` doesn't support structured output with Gemini 2.5
models, so upgrade to Gemini 3 or newer if you use `chat_structured()`.

Use
[`google_upload()`](https://ellmer.tidyverse.org/dev/reference/google_upload.md)
to upload files (PDFs, images, video, audio, etc.)

### Authentication

These functions try a number of authentication strategies, in this
order:

- An API key set in the `GOOGLE_API_KEY` or `GEMINI_API_KEY` env var
  (Gemini only).

- Viewer-based credentials on Posit Connect, if the connectcreds package
  is installed.

- Google's default application credentials, if the gargle package is
  installed.

- A browser-based OAuth flow, if you're in an interactive session
  (Gemini only). On a hosted session (e.g. Posit Workbench or Google
  Colab), the browser can't redirect back to R, so you'll be shown a
  code to paste into the console instead. Set the
  `ELLMER_GEMINI_OAUTH_CLIENT` env var to `"desktop"` or `"web"` to
  force one flow or the other.

  Browser sign-in doesn't give access to file uploads, so the
  `$file_upload()` and related methods,
  [`google_upload()`](https://ellmer.tidyverse.org/dev/reference/google_upload.md),
  and
  [`batch_chat()`](https://ellmer.tidyverse.org/dev/reference/batch_chat.md)
  won't work with it. Use an API key or application default credentials
  for those.

## Usage

``` r
chat_google_gemini(
  system_prompt = NULL,
  base_url = "https://generativelanguage.googleapis.com/v1beta/",
  api_key = NULL,
  credentials = NULL,
  model = NULL,
  params = NULL,
  api_args = list(),
  api_headers = character(),
  echo = NULL
)

chat_google_vertex(
  location = Sys.getenv("GOOGLE_CLOUD_LOCATION"),
  project_id = Sys.getenv("GOOGLE_CLOUD_PROJECT"),
  system_prompt = NULL,
  model = NULL,
  params = NULL,
  api_args = list(),
  api_headers = character(),
  echo = NULL
)

models_google_gemini(
  base_url = "https://generativelanguage.googleapis.com/v1beta/",
  api_key = NULL,
  credentials = NULL
)

models_google_vertex(
  location = Sys.getenv("GOOGLE_CLOUD_LOCATION"),
  project_id = Sys.getenv("GOOGLE_CLOUD_PROJECT"),
  credentials = NULL
)
```

## Arguments

- system_prompt:

  A system prompt to set the behavior of the assistant.

- base_url:

  The base URL to the API endpoint.

- api_key:

  **\[deprecated\]** Use `credentials` instead.

- credentials:

  A function that returns a list of authentication headers or `NULL`,
  the default, to use ambient credentials. See above for details.

- model:

  The model to use for the chat (defaults to "gemini-3.8-flash"). We
  regularly update the default, so we strongly recommend explicitly
  specifying a model for anything other than casual use. Use
  `models_google_gemini()` to see all options.

- params:

  Common model parameters, usually created by
  [`params()`](https://ellmer.tidyverse.org/dev/reference/params.md).

- api_args:

  Named list of arbitrary extra arguments appended to the body of every
  chat API call. `chat_google_gemini()` uses the [Interactions
  API](https://aistudio.google.com/docs/interactions-overview) and
  `chat_google_vertex()` the [generateContent
  API](https://cloud.google.com/vertex-ai/generative-ai/docs/model-reference/inference),
  so use the field names from the matching request body.

- api_headers:

  Named character vector of arbitrary extra headers appended to every
  chat API call.

- echo:

  One of the following options:

  - `none`: don't emit any output (default when running in a function).

  - `output`: echo text and tool-calling output as it streams in
    (default when running at the console).

  - `all`: echo all input and output.

  Note this only affects the
  [`chat()`](https://ellmer.tidyverse.org/dev/reference/chat-any.md)
  method.

- location:

  Location, e.g. `us-east1`, `me-central1`, `africa-south1` or `global`.

- project_id:

  Project ID.

## Value

A [Chat](https://ellmer.tidyverse.org/dev/reference/Chat.md) object.

## See also

Other chatbots:
[`chat_anthropic()`](https://ellmer.tidyverse.org/dev/reference/chat_anthropic.md),
[`chat_aws_bedrock()`](https://ellmer.tidyverse.org/dev/reference/chat_aws_bedrock.md),
[`chat_azure_openai()`](https://ellmer.tidyverse.org/dev/reference/chat_azure_openai.md),
[`chat_cloudflare()`](https://ellmer.tidyverse.org/dev/reference/chat_cloudflare.md),
[`chat_databricks()`](https://ellmer.tidyverse.org/dev/reference/chat_databricks.md),
[`chat_deepseek()`](https://ellmer.tidyverse.org/dev/reference/chat_deepseek.md),
[`chat_github()`](https://ellmer.tidyverse.org/dev/reference/chat_github.md),
[`chat_groq()`](https://ellmer.tidyverse.org/dev/reference/chat_groq.md),
[`chat_huggingface()`](https://ellmer.tidyverse.org/dev/reference/chat_huggingface.md),
[`chat_llamacpp()`](https://ellmer.tidyverse.org/dev/reference/chat_llamacpp.md),
[`chat_lmstudio()`](https://ellmer.tidyverse.org/dev/reference/chat_lmstudio.md),
[`chat_mistral()`](https://ellmer.tidyverse.org/dev/reference/chat_mistral.md),
[`chat_ollama()`](https://ellmer.tidyverse.org/dev/reference/chat_ollama.md),
[`chat_openai()`](https://ellmer.tidyverse.org/dev/reference/chat_openai.md),
[`chat_openai_compatible()`](https://ellmer.tidyverse.org/dev/reference/chat_openai_compatible.md),
[`chat_openrouter()`](https://ellmer.tidyverse.org/dev/reference/chat_openrouter.md),
[`chat_perplexity()`](https://ellmer.tidyverse.org/dev/reference/chat_perplexity.md),
[`chat_portkey()`](https://ellmer.tidyverse.org/dev/reference/chat_portkey.md),
[`chat_posit()`](https://ellmer.tidyverse.org/dev/reference/chat_posit.md)

## Examples

``` r
if (FALSE) { # \dontrun{
chat <- chat_google_gemini()
chat$chat("Tell me three jokes about statisticians")
} # }
```
