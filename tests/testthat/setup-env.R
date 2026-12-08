# Base URL env vars would redirect requests away from the recorded cassettes
withr::local_envvar(
  OPENAI_BASE_URL = NA,
  ANTHROPIC_BASE_URL = NA,
  AWS_ENDPOINT_URL_BEDROCK = NA,
  AWS_ENDPOINT_URL_BEDROCK_RUNTIME = NA,
  AWS_ENDPOINT_URL_BEDROCK_MANTLE = NA,
  .local_envir = teardown_env()
)
