library(dplyr, warn.conflicts = FALSE)
library(tidyr)
library(stringr)

# --- constants --------------------------------------------------------------

# Bump SCHEMA_VERSION for ANY change to the column structure: adding, removing,
# renaming, or changing the type of a column. Updating row values (new models,
# new prices) does not require a bump. When bumped, set min_ellmer_version to
# the release that introduces the new schema so users know which version to
# install. Update both values together whenever the schema changes.
SCHEMA_VERSION <- 1L
MIN_ELLMER_VERSION <- "0.5.0"

litellm_url <- "https://raw.githubusercontent.com/BerriAI/litellm/refs/heads/main/model_prices_and_context_window.json"
posit_url <- "https://assistant.posit.co/data/model-info.json"


# --- fetch data --------------------------------------------------------------

cli::cli_progress_step("Fetching litellm prices")
litellm_prices <- jsonlite::read_json(litellm_url)

cli::cli_progress_step("Fetching Posit AI prices")
posit_info <- jsonlite::read_json(posit_url)
stopifnot(
  "Expected a Posit AI markup" = is.numeric(
    posit_info$positAiPass$markupMultiplier
  )
)

cli::cli_progress_step("Transforming prices")
df <- tibble::enframe(litellm_prices, "model", "data")

all_prices <- df |>
  filter(model != "sample_spec") |>
  unnest_wider(data) |>
  select(
    provider = "litellm_provider",
    model,
    starts_with("input_cost_per_token"),
    starts_with("output_cost_per_token"),
    starts_with("cache_read_input_token_cost")
  ) |>
  rename_with(\(x) {
    x |>
      str_replace("input_cost_per_token", "input") |>
      str_replace("output_cost_per_token", "output") |>
      str_replace("cache_read_input_token_cost", "cached_input")
  }) |>
  pivot_longer(
    !(provider:model),
    names_to = c(".value", "variant"),
    names_pattern = "(input|output|cached_input)_?(.*)",
    values_drop_na = TRUE
  ) |>
  arrange(provider, model, variant) |>
  mutate(
    input = round(input * 1e6, digits = 6),
    output = round(output * 1e6, digits = 6),
    cached_input = round(cached_input * 1e6, digits = 6),
    model = stringr::str_remove(model, paste0(provider, "/"))
  ) |>
  filter(input > 0 | output > 0)

# fmt: skip
provider_lookup <- tribble(
  ~litellm_provider, ~provider,
  "openai",                    "OpenAI",
  "anthropic",                 "Anthropic",

  "gemini",                    "Google/Gemini",
  "vertex_ai-language-models", "Google/Vertex",
  "azure",                     "Azure/OpenAI",
  "bedrock",                   "AWS/Bedrock",
  "bedrock_converse",          "AWS/Bedrock",
  "bedrock_mantle",            "AWS/Bedrock",
  "mistral",                   "Mistral",
  "groq",                      "Groq",
)

prices <- all_prices |>
  inner_join(provider_lookup, join_by(provider == litellm_provider)) |>
  mutate(provider = provider.y, provider.y = NULL) |>
  distinct(provider, model, variant, .keep_all = TRUE) |>
  arrange(provider, model, variant)

# Posit AI publishes the model provider rates for its models along with the
# markup the service applies. Models without `positAiPass` aren't served by
# the gateway.
posit_rates <- tibble::tibble(data = posit_info$models) |>
  unnest_wider(data) |>
  filter(!vapply(positAiPass, is.null, logical(1))) |>
  select(model = "id", "tokenPricing") |>
  unnest_wider(tokenPricing)

posit_prices <- posit_rates |>
  transmute(
    provider = "Posit",
    model,
    variant = "",
    across(
      c(
        input = inputPerMillion,
        output = outputPerMillion,
        cached_input = cacheReadPerMillion
      ),
      \(x) round(x * posit_info$positAiPass$markupMultiplier, digits = 6)
    )
  )

prices <- bind_rows(prices, posit_prices) |>
  arrange(provider, model, variant)

cli::cli_progress_done()

# --- thinking defaults -------------------------------------------------------

# Whether each model thinks when the user hasn't asked it to, for
# `Chat$get_thinking()`. Models with no recorded default are dropped, so that
# they're reported as unknown. That includes models without
# `supports_reasoning`: litellm often leaves it off regional and reseller
# copies of reasoning models, so its absence doesn't mean a model can't think.
cli::cli_progress_step("Deriving thinking defaults")

# fmt: skip
thinking_provider_lookup <- bind_rows(
  provider_lookup,
  tribble(
    ~litellm_provider, ~provider,
    "databricks",      "Databricks",
  )
)

thinking_states <- c("always", "on", "off")

model_thinking <- df |>
  filter(model != "sample_spec") |>
  unnest_wider(data) |>
  filter(mode %in% c("chat", "responses")) |>
  inner_join(thinking_provider_lookup, join_by(litellm_provider)) |>
  transmute(
    provider,
    model = str_remove(model, paste0(litellm_provider, "/")),
    thinking = case_when(
      !coalesce(supports_reasoning, FALSE) ~ NA,
      coalesce(thinking_always_on, FALSE) ~ "always",
      coalesce(thinking_on_by_default, FALSE) ~ "on",
      default_reasoning_effort == "none" ~ "off",
      !is.na(default_reasoning_effort) ~ "on"
    )
  ) |>
  filter(!is.na(thinking)) |>
  # Bedrock lists some models under several APIs; keep the strongest state
  arrange(provider, model, match(thinking, thinking_states)) |>
  distinct(provider, model, .keep_all = TRUE)

posit_thinking <- model_thinking |>
  filter(
    provider %in% c("Anthropic", "OpenAI"),
    model %in% posit_rates$model
  ) |>
  mutate(provider = "Posit")

model_thinking <- bind_rows(model_thinking, posit_thinking) |>
  arrange(provider, model) |>
  as.data.frame()

cli::cli_alert_info(
  "Models with a known thinking default: {nrow(model_thinking)}"
)

stopifnot(
  "Expected at least 100 models with a thinking default" = nrow(
    model_thinking
  ) >=
    100,
  "Expected every thinking state" = all(
    thinking_states %in% model_thinking$thinking
  )
)

cli::cli_progress_done()

# --- sanity checks -----------------------------------------------------------

source("data-raw/price-providers.R")

cli::cli_alert_info("Rows: {nrow(prices)}")
cli::cli_alert_info("Providers: {n_distinct(prices$provider)}")

stopifnot(
  "Expected at least 1000 rows" = nrow(prices) >= 1000,
  "Expected at least 5 Posit models" = n_distinct(posit_prices$model) >= 5
)
validate_price_providers(
  prices,
  expected = unique(c(provider_lookup$provider, "Posit"))
)

# --- snapshot metadata -------------------------------------------------------
timestamp_now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

previous <- tryCatch(
  jsonlite::read_json("data-raw/prices.json", simplifyVector = TRUE),
  error = function(cnd) NULL
)

to_json <- function(x) {
  jsonlite::toJSON(
    x,
    dataframe = "rows",
    auto_unbox = TRUE,
    digits = 6,
    pretty = TRUE
  )
}

prices_unchanged <- is.list(previous) &&
  identical(as.integer(previous$schema_version), SCHEMA_VERSION) &&
  identical(to_json(prices), to_json(previous$data))

attr(prices, "schema_version") <- SCHEMA_VERSION
attr(prices, "updated_at") <- timestamp_now

prices_envelope <- list(
  # schema_version and min_ellmer_version protect old ellmer versions from
  # using incompatible pricing data when the pricing data structure is updated
  schema_version = SCHEMA_VERSION,
  min_ellmer_version = MIN_ELLMER_VERSION,
  updated_at = timestamp_now,
  data = prices
)

# --- schema validation -------------------------------------------------------

cli::cli_progress_step("Validating schema")
prices_json <- to_json(prices_envelope)
valid <- jsonvalidate::json_validate(
  prices_json,
  "data-raw/prices.schema.json",
  engine = "ajv",
  error = TRUE
)
cli::cli_progress_done()

# --- write outputs -----------------------------------------------------------

bundled <- new.env()
load("R/sysdata.rda", envir = bundled)
thinking_unchanged <- identical(bundled$model_thinking, model_thinking)

if (prices_unchanged) {
  cli::cli_alert_success("Pricing data has not changed since the last update")
  # Keep the bundled timestamp in step with prices.json
  prices <- bundled$prices
} else {
  writeLines(to_json(prices_envelope), "data-raw/prices.json")
}

if (!prices_unchanged || !thinking_unchanged) {
  usethis::use_data(prices, model_thinking, overwrite = TRUE, internal = TRUE)
}

# --- AWS Bedrock APIs --------------------------------------------------------

# Bedrock reaches most models through the Converse API on the bedrock-runtime
# endpoint, so ellmer only needs to know about the models Converse *can't*
# serve. Those live on the bedrock-mantle endpoint and speak either the OpenAI
# Responses API or the Anthropic Messages API.
cli::cli_progress_step("Deriving Bedrock APIs")

bedrock_models <- df |>
  filter(model != "sample_spec") |>
  unnest_wider(data) |>
  filter(str_detect(litellm_provider, "^bedrock")) |>
  select(litellm_provider, model, supported_endpoints) |>
  mutate(
    model = str_remove(model, paste0(litellm_provider, "/")),
    # Match models across endpoints by stripping the cross-region inference
    # prefix and the version suffix, which the two endpoints spell differently
    # (bedrock_converse/openai.gpt-oss-120b-1:0 vs bedrock_mantle/openai.gpt-oss-120b).
    key = model |>
      str_remove("^(us|eu|apac|au|jp|ca|global)\\.") |>
      str_remove("-v?\\d+(:\\d+)?$")
  )

on_runtime <- bedrock_models |>
  filter(litellm_provider != "bedrock_mantle") |>
  pull(key)

# litellm records supported_endpoints only for the OpenAI-compatible APIs; it
# has no data on which models speak the Anthropic Messages API, so those are
# maintained by hand.
# fmt: skip
bedrock_messages <- tribble(
  ~model,                            ~api,
  "anthropic.claude-mythos-5",       "messages",
  "anthropic.claude-mythos-preview", "messages",
)

bedrock_apis <- bedrock_models |>
  filter(litellm_provider == "bedrock_mantle", !key %in% on_runtime) |>
  filter(vapply(
    supported_endpoints,
    \(x) "/v1/responses" %in% x,
    logical(1)
  )) |>
  transmute(model, api = "responses") |>
  bind_rows(bedrock_messages) |>
  distinct(model, .keep_all = TRUE) |>
  arrange(model)

cli::cli_alert_info(
  "Bedrock models needing a non-Converse API: {nrow(bedrock_apis)}"
)

stopifnot(
  "Expected some bedrock_mantle models" = any(
    bedrock_models$litellm_provider == "bedrock_mantle"
  ),
  "Expected at least 5 non-Converse models" = nrow(bedrock_apis) >= 5
)

entries <- sprintf('  "%s" = "%s"', bedrock_apis$model, bedrock_apis$api)
entries[-length(entries)] <- paste0(entries[-length(entries)], ",")

writeLines(
  c(
    "# Generated by data-raw/prices.R: do not edit by hand",
    "",
    "# Bedrock models that the Converse API can't serve, and the API to use",
    "# instead. Anything not listed here is assumed to work with Converse.",
    "aws_bedrock_model_apis <- c(",
    entries,
    ")"
  ),
  "R/provider-aws-api.R"
)

cli::cli_progress_done()
