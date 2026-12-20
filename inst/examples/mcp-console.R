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
  inherit_environment = FALSE,
  environment = c(HOME = path.expand("~"), PATH = Sys.getenv("PATH")),
  r = list(vanilla = TRUE, resolution = "disabled"),
  python = list(managed = list(resolution = "fixed")),
  sandbox = list(filesystem = list(deny_if_exists = private))
)
send <- mcp.console::console_tools(config, project = tempdir())$send

# Two ways to describe the same input. Each call is one Jupyter-style
# cell or a standalone command.
lark <- r"(
start: language NEWLINE SOURCE | control NEWLINE?
language: "%%r" | "%%python" | "%%sql"
control: "%%interrupt" | "%%restart"
NEWLINE: /\r?\n/
SOURCE: /[\s\S]+/
)"
regex <- r"(^%%(?:(r|python|sql)\r?\n([\s\S]+)|(interrupt|restart)(?:\r?\n)?)\z)"

# Reuse the regex in R to extract the header and preserve the source.
console <- function(input) {
  cell <- strcapture(
    regex,
    input,
    list(language = "", code = "", control = ""),
    perl = TRUE
  )
  stopifnot(!anyNA(cell))
  if (nzchar(cell$control)) {
    send(control = cell$control)
  } else {
    do.call(send, setNames(list(cell$code), cell$language))
  }
}

description <- paste(
  "Run one cell in a persistent session. Start with %%r, %%python or %%sql",
  "on its own line. Use %%interrupt alone to interrupt work or %%restart",
  "alone to discard the session's state and start over."
)
lark_tool <- openai_tool_custom(console, description, grammar = lark)
regex_tool <- openai_tool_custom(
  console,
  description,
  grammar = regex,
  syntax = "regex"
)

chat <- chat_openai(echo = "output")
chat$register_tool(lark_tool) # Or register regex_tool instead.

# Review each proposed action before running it.
chat$on_tool_request(function(request) {
  prompt <- if (startsWith(request@arguments$input, "%%restart")) {
    "Restart Console and discard all live session state?"
  } else {
    "Allow this Console request?"
  }
  if (!isTRUE(utils::askYesNo(prompt))) {
    tool_reject()
  }
})

# chat$chat("Calculate the sum of 1 through 100 in R, Python and SQL.")
