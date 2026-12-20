# Install the mcp.console R package and mcp-console executable first.
# See https://posit-dev.github.io/mcp-console/r/
# Configure OPENAI_API_KEY before running this example.
library(ellmer)

# Console can read host files by default. Add other private paths here.
private <- c(
  path.expand("~/.Renviron"),
  file.path(getwd(), ".Renviron"),
  tools::R_user_dir("ellmer", "config")
)
config <- mcp.console::ConsoleConfig(
  languages = "r",
  inherit_environment = FALSE,
  environment = c(HOME = path.expand("~"), PATH = Sys.getenv("PATH")),
  r = list(vanilla = TRUE, resolution = "disabled"),
  sandbox = list(filesystem = list(deny_if_exists = private))
)
send <- mcp.console::console_tools(config, project = tempdir())$send

# One Jupyter-style cell per call. Only the first line is a directive.
# %%r
# x <- 1:10
# x %% 3
grammar <- r"(
start: "%%r" NEWLINE SOURCE
NEWLINE: /\r?\n/
SOURCE: /[\s\S]+/
)"

console <- function(cell) {
  code <- sub("^%%r\r?\n", "", cell)
  stopifnot(code != cell, nzchar(code))
  send(r = code)
}

chat <- chat_openai(echo = "output")
chat$register_tool(openai_tool_custom(
  console,
  "Run one R cell in a persistent session. Start with %%r on its own line.",
  grammar = grammar
))

# Review each proposed cell in the console before running it.
chat$on_tool_request(function(request) {
  if (!isTRUE(utils::askYesNo("Run this cell?"))) {
    tool_reject()
  }
})

# chat$chat("Use R to extract the IDs from sample-01.csv and sample-02.csv.")
