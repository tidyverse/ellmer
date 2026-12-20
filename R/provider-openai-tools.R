#' @include provider-openai.R
NULL

#' Define an OpenAI tool that accepts free-form text
#'
#' @description
#' Use `openai_tool_custom()` with [chat_openai()] to let the model write
#' a single string, such as a block of source code.
#' The model can use quotes, backslashes and newlines directly. Use [tool()]
#' for functions that take structured arguments.
#'
#' @details
#' In a `chat$on_tool_request()` callback, `request@arguments$input` contains
#' the original string. Review untrusted code before executing it and use
#' an appropriate sandbox.
#'
#' @param fun A function called with one string. It can return any of the
#'   values supported by [tool()].
#' @inheritParams tool
#' @param ... Must be empty.
#' @returns A [ToolDef] you can register with `chat$register_tool()`.
#' @seealso [OpenAI custom tools](https://developers.openai.com/api/docs/guides/function-calling#custom-tools)
#' @family tool calling helpers
#' @export
#' @examples
#' count_lines <- function(code) length(strsplit(code, "\n")[[1]])
#' lines <- openai_tool_custom(count_lines, "Count lines of source code.")
#' lines("x <- 1\nx + 1")
openai_tool_custom <- function(
  fun,
  description,
  ...,
  name = NULL,
  annotations = list()
) {
  check_dots_empty()
  check_function(fun)
  if (is.null(name) && is.name(substitute(fun))) {
    name <- as.character(substitute(fun))
  }
  OpenAICustomTool(tool(
    function(input) fun(input),
    description,
    name = name,
    arguments = list(input = type_string()),
    convert = FALSE,
    annotations = annotations
  ))
}

OpenAICustomTool <- new_class(
  "OpenAICustomTool",
  parent = ToolDef,
  constructor = function(tool) new_object(tool)
)

method(as_json, list(ProviderOpenAI, OpenAICustomTool)) <- function(
  provider,
  x,
  ...
) {
  list(type = "custom", name = x@name, description = x@description)
}

#' OpenAI web search tool
#'
#' @description
#' Enables OpenAI models to search the web for up-to-date information. The search
#' behavior varies by model: non-reasoning models perform simple searches, while
#' reasoning models can perform agentic, iterative searches.
#'
#' Learn more at <https://developers.openai.com/api/docs/guides/tools-web-search>
#'
#' @param allowed_domains Character vector. Restrict searches to specific domains
#'   (e.g., `c("nytimes.com", "bbc.com")`). Maximum 20 domains. URLs will be
#'   automatically cleaned (http/https prefixes removed).
#' @param user_location List with optional elements: `country` (2-letter ISO code),
#'   `city`, `region`, and `timezone` (IANA timezone) to localize search results.
#' @param external_web_access Logical. Whether to allow live internet access
#'   (`TRUE`, default) or use only cached/indexed results (`FALSE`).
#'
#' @family built-in tools
#' @export
#' @examples
#' \dontrun{
#' chat <- chat_openai()
#' chat$register_tool(openai_tool_web_search())
#' chat$chat("Very briefly summarise the top 3 news stories of the day")
#' chat$chat("Of those stories, which one do you think was the most interesting?")
#' }
openai_tool_web_search <- function(
  allowed_domains = NULL,
  user_location = NULL,
  external_web_access = TRUE
) {
  check_character(allowed_domains, allow_null = TRUE)
  check_bool(external_web_access)

  # Strip http/https from domains
  if (!is.null(allowed_domains)) {
    allowed_domains <- sub("^https?://", "", allowed_domains)
  }

  json <- compact(list(
    type = "web_search",
    filters = if (!is.null(allowed_domains)) {
      list(allowed_domains = allowed_domains)
    },
    user_location = user_location,
    external_web_access = external_web_access
  ))
  ToolBuiltIn(
    name = "web_search",
    description = "Search the web for up-to-date information.",
    annotations = tool_annotations(
      title = "Web search",
      read_only_hint = TRUE,
      open_world_hint = TRUE
    ),
    json = json
  )
}
